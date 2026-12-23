const std = @import("std");
const stack_budget = @import("src/base/stack_budget.zig");
const builtin = @import("builtin");
const downstream_package = @import("src/build/downstream_package.zig");
const modules = @import("src/build/modules.zig");
const zig_test_suites = @import("src/build/zig_test_suites.zig");
const arm32_eval = @import("src/build/arm32_eval.zig");
const arm32_unit = @import("src/build/arm32_unit.zig");
const glibc_stub_build = @import("src/build/glibc_stub.zig");
const ci_steps = @import("src/build/ci_steps.zig");
const cache_roots = @import("src/build/cache_roots.zig");
const roc_target = @import("src/target/mod.zig");
const TestFixturePlan = @import("src/build/test_fixtures.zig").Plan;
const isImmutableNixStorePath = @import("src/build/nix_path.zig").isImmutableStorePath;
var test_fixtures: TestFixturePlan = undefined;
const Dependency = std.Build.Dependency;
const OptimizeMode = std.builtin.OptimizeMode;
const ResolvedTarget = std.Build.ResolvedTarget;
const Step = std.Build.Step;

var build_checks_exe: ?*Step.Compile = null;

fn buildChecksRun(b: *std.Build, command: []const u8) *Step.Run {
    const exe = build_checks_exe orelse blk: {
        // ReleaseFast on purpose. The source checks read every Zig file under
        // src/: together they take about 0.3 s this way and 6 s as a Debug
        // build, which is what Debug would save in compile time on a cold
        // cache and a loss on every run after that.
        const tool = b.addExecutable(.{
            .name = "roc-build-checks",
            .root_module = b.createModule(.{
                .root_source_file = b.path("src/build/check_runner.zig"),
                .target = hostToolTarget(b, .fast),
                .optimize = .fast,
            }),
        });
        build_checks_exe = tool;
        break :blk tool;
    };
    const run = b.addRunArtifact(exe);
    run.step.name = command;
    run.addArg(command);
    run.setCwd(b.path("."));
    // Check commands operate on declared, staged source trees. Git/JJ and
    // mutation commands intentionally execute every time.
    if (std.mem.startsWith(u8, command, "check-") and
        !std.mem.eql(u8, command, "check-snapshot-diff"))
    {
        const inputs = b.addWriteFiles();
        _ = inputs.addCopyDirectory(b.path("src"), "src", .{ .include_extensions = &.{ ".zig", ".roc", ".pl" } });
        _ = inputs.addCopyDirectory(b.path("test"), "test", .{ .include_extensions = &.{".roc"} });
        _ = inputs.addCopyDirectory(b.path("ci"), "ci", .{ .exclude_extensions = &.{ ".pyc", ".pyo" } });
        _ = inputs.addCopyFile(b.path("design.md"), "design.md");
        run.setCwd(inputs.getDirectory());
        run.expectExitCode(0);
    }
    return run;
}

// Cross-compile target definitions

/// Cross-compile target specification
const CrossTarget = struct {
    name: []const u8,
    query: std.Target.Query,
    /// The test platforms that list this target, or null for every platform
    /// in `all_test_platform_dirs`.
    platforms: ?[]const []const u8 = null,
    /// The C runtime files this target's platforms link, copied from what the
    /// pinned Zig links for the target (`zigLibcRuntime`) rather than
    /// committed.
    zig_runtime: []const []const u8 = &.{},
    /// Start files committed in `int`'s target directory that the target's
    /// other platforms link too, copied there rather than committed again.
    int_start_files: []const []const u8 = &.{},

    fn listedBy(self: CrossTarget, platform_dir: []const u8) bool {
        const platforms = self.platforms orelse return true;
        for (platforms) |listed| {
            if (std.mem.eql(u8, listed, platform_dir)) return true;
        }
        return false;
    }
};

/// Musl-only cross-compile targets (static linking)
const musl_cross_targets = [_]CrossTarget{
    .{ .name = "x64musl", .query = .{ .cpu_arch = .x86_64, .os_tag = .linux, .abi = .musl } },
    .{ .name = "arm64musl", .query = .{ .cpu_arch = .aarch64, .os_tag = .linux, .abi = .musl } },
    .{
        .name = "arm32musl",
        .query = .{ .cpu_arch = .arm, .os_tag = .linux, .abi = .musleabihf },
        .platforms = &.{ "int", "fx", "fx-open" },
        .zig_runtime = &.{ "libc.a", "libzigc.a" },
    },
};

/// Glibc cross-compile targets (dynamic linking)
const glibc_cross_targets = [_]CrossTarget{
    .{ .name = "x64glibc", .query = .{ .cpu_arch = .x86_64, .os_tag = .linux, .abi = .gnu } },
    .{ .name = "arm64glibc", .query = .{ .cpu_arch = .aarch64, .os_tag = .linux, .abi = .gnu } },
    // Named for its RocTarget, as the platforms' target directories are.
    // `str`, `dylib` and `archive` also list glibc targets, but the arm32
    // lane builds only these platforms against glibc.
    .{
        .name = "arm32linux",
        .query = .{ .cpu_arch = .arm, .os_tag = .linux, .abi = .gnueabihf },
        .platforms = &.{ "int", "fx", "fx-open" },
        .zig_runtime = &.{"Scrt1.o"},
        .int_start_files = &.{ "crti.o", "crtn.o" },
    },
};

/// Windows cross-compile targets
const windows_cross_targets = [_]CrossTarget{
    .{ .name = "x64win", .query = .{ .cpu_arch = .x86_64, .os_tag = .windows, .abi = .msvc } },
    .{ .name = "x64mingw", .query = .{ .cpu_arch = .x86_64, .os_tag = .windows, .abi = .gnu } },
    .{ .name = "arm64win", .query = .{ .cpu_arch = .aarch64, .os_tag = .windows, .abi = .msvc } },
    .{ .name = "arm64mingw", .query = .{ .cpu_arch = .aarch64, .os_tag = .windows, .abi = .gnu } },
};

/// MinGW C runtime files that a `*mingw` target must find next to `host.lib`.
///
/// A MinGW link passes `-lldmingw /nodefaultlib` and then only the inputs the
/// platform declares (see `src/cli/linker.zig`), so the startup object, the
/// compiled runtime archives, and the UCRT/Win32 import libraries all have to
/// live in the platform's `targets/<target>/` directory. `test/fx` holds the
/// checked-in copy (regenerate with `ci/vendor_mingw_runtime.py`) and the build
/// copies it into the other test platforms rather than committing duplicates.
const mingw_runtime_files = @import("src/echo_platform/mingw_runtime.zig").files;

/// Copies fx's checked-in MinGW C runtime into another test platform's
/// `platform/targets/<target_name>/` directory, so a `*mingw` link finds every
/// input the platform declares without committing more copies of the same
/// binaries. Returns the step so callers can order it after the host build.
fn copyMingwRuntimeToTestPlatform(
    b: *std.Build,
    platform_dir: []const u8,
    target_name: []const u8,
) *Step {
    const copy = b.addWriteFiles();
    for (mingw_runtime_files) |runtime_filename| {
        test_fixtures.copy(
            copy,
            b.path(b.pathJoin(&.{ "test/fx/platform/targets", target_name, runtime_filename })),
            b.pathJoin(&.{ "test", platform_dir, "platform/targets", target_name, runtime_filename }),
        );
    }
    return &copy.step;
}

/// MSVC-ABI runtime files that a `*win` target must find next to `host.lib`.
///
/// An MSVC link passes `/nodefaultlib` and then only the inputs the platform
/// declares (see `src/cli/linker.zig`), exactly like a MinGW one, so nothing
/// comes from a Visual Studio or Windows SDK install. The import libraries
/// carry no compiled code, so they are the checked-in files of the matching
/// `*mingw` target; the startup archive is built from
/// `src/default_platform/msvc_runtime/`.
const msvc_runtime = @import("src/echo_platform/msvc_runtime.zig");

var archive_member_names_tool: ?*Step.Compile = null;

/// Zig names archive members after the paths of the objects it packed, which
/// puts a `.zig-cache` key and the build machine's home directory into the
/// archive. Every archive `roc` embeds goes through this tool first, which
/// strips the names to bare file names (see src/build/archive_member_names.zig).
///
/// Debug, like the archive checker: each run takes about 20 ms in either mode,
/// so a ReleaseSafe build only added its LLVM compile time to every cold cache.
fn archiveMemberNamesTool(b: *std.Build) *Step.Compile {
    if (archive_member_names_tool) |tool| return tool;
    const tool = b.addExecutable(.{
        .name = "archive_member_names",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/archive_member_names.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
        }),
    });
    configureBackend(tool, b.graph.host);
    archive_member_names_tool = tool;
    return tool;
}

/// `archive` with its member names stripped to bare file names.
fn bareArchiveMemberNames(b: *std.Build, os: std.Target.Os.Tag, archive: std.Build.LazyPath, basename: []const u8) std.Build.LazyPath {
    const run = b.addRunArtifact(archiveMemberNamesTool(b));
    run.addArg(@tagName(os));
    run.addFileArg(archive);
    return run.addOutputFileArg(basename);
}

var zig_libc_runtime_tool: ?*Step.Compile = null;

/// The tool that copies the C runtime files the pinned Zig links for a target
/// (see src/build/zig_libc_runtime.zig).
///
/// Debug, like the archive member name tool: a run waits on the Zig link it
/// starts, and the tool's own work is a scan of one link line and a few file
/// copies, so a ReleaseSafe build would only add its LLVM compile time to
/// every cold cache.
fn zigLibcRuntimeTool(b: *std.Build) *Step.Compile {
    if (zig_libc_runtime_tool) |tool| return tool;
    const tool = b.addExecutable(.{
        .name = "zig_libc_runtime",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/zig_libc_runtime.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
        }),
    });
    configureBackend(tool, b.graph.host);
    zig_libc_runtime_tool = tool;
    return tool;
}

/// A directory holding `cross_target.zig_runtime`, the C runtime files the
/// pinned Zig links for the target. The step reruns when the Zig version or
/// path, or the requested file names, change.
fn zigLibcRuntime(b: *std.Build, cross_target: CrossTarget) std.Build.LazyPath {
    const run = b.addRunArtifact(zigLibcRuntimeTool(b));
    run.addArg(b.graph.zig_exe);
    run.addArg(cross_target.query.zigTriple(b.allocator) catch @panic("OOM"));
    const dir = run.addOutputDirectoryArg(b.fmt("zig_libc_runtime_{s}", .{cross_target.name}));
    run.addArgs(cross_target.zig_runtime);
    return dir;
}

/// Run the zig_libc_runtime tool with a relative `ZIG_GLOBAL_CACHE_DIR`. The
/// tool links in a directory of its own, so it must resolve the cache against
/// its own cwd before handing it to Zig, or the files it copies are named
/// relative to a different directory. It runs in the local cache directory,
/// and its global cache is a directory there, which the first run fills with
/// the target's glibc start files. The run fails unless it copies the file.
fn zigLibcRuntimeRelativeCacheCheck(b: *std.Build) *Step {
    const run = b.addRunArtifact(zigLibcRuntimeTool(b));
    run.setCwd(.{ .relative = .{ .base = .local_cache } });
    run.setEnvironmentVariable("ZIG_GLOBAL_CACHE_DIR", "zig-libc-runtime-relative-cache");
    run.addArg(b.graph.zig_exe);
    run.addArg("arm-linux-gnueabihf");
    _ = run.addOutputDirectoryArg("zig_libc_runtime_relative_cache");
    run.addArg("Scrt1.o");
    return &run.step;
}

/// One startup archive per architecture, shared by every platform it is copied to.
var msvc_runtime_libs: [2]?std.Build.LazyPath = .{ null, null };

/// The MSVC-ABI startup archive for `target_name` (`x64win` or `arm64win`):
/// process and DLL entry points, the TLS directory, the routines vcruntime
/// supplies, and compiler-rt, each in its own archive member so a link pulls
/// only what it references.
fn msvcRuntimeLib(b: *std.Build, target_name: []const u8) std.Build.LazyPath {
    const is_arm64 = std.mem.startsWith(u8, target_name, "arm64");
    const slot = &msvc_runtime_libs[@intFromBool(is_arm64)];
    if (slot.*) |lib| return lib;

    const target = b.resolveTargetQuery(.{
        .cpu_arch = if (is_arm64) .aarch64 else .x86_64,
        .os_tag = .windows,
        .abi = .msvc,
    });
    const arch_name = if (is_arm64) "arm64" else "x64";
    const lib = b.addLibrary(.{
        .name = b.fmt("msvc_runtime_{s}", .{arch_name}),
        .linkage = .static,
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/default_platform/msvc_runtime/exe_startup.zig"),
            .target = target,
            .optimize = .ReleaseFast,
            .strip = true,
            .stack_check = false,
            .link_libc = false,
        }),
    });
    // The C memory routines' implementations, built without builtin
    // recognition so their loops are never turned back into calls to
    // themselves.
    const fast_mem = b.createModule(.{
        .root_source_file = b.path("src/fast_mem.zig"),
        .no_builtin = true,
    });
    const Member = struct { name: []const u8, source: std.Build.LazyPath };
    for ([_]Member{
        .{ .name = "dll_startup", .source = b.path("src/default_platform/msvc_runtime/dll_startup.zig") },
        .{ .name = "tls", .source = b.path("src/default_platform/msvc_runtime/tls.zig") },
        .{ .name = "fltused", .source = b.path("src/default_platform/msvc_runtime/fltused.zig") },
        .{ .name = "memcpy", .source = b.path("src/default_platform/msvc_runtime/memcpy.zig") },
        .{ .name = "memmove", .source = b.path("src/default_platform/msvc_runtime/memmove.zig") },
        .{ .name = "memset", .source = b.path("src/default_platform/msvc_runtime/memset.zig") },
        .{ .name = "memcmp", .source = b.path("src/default_platform/msvc_runtime/memcmp.zig") },
    }) |member| {
        const obj = b.addObject(.{
            .name = b.fmt("msvc_runtime_{s}_{s}", .{ member.name, arch_name }),
            .root_module = b.createModule(.{
                .root_source_file = member.source,
                .target = target,
                .optimize = .ReleaseFast,
                .strip = true,
                .stack_check = false,
                .link_libc = false,
                .imports = &.{.{ .name = "fast_mem", .module = fast_mem }},
            }),
        });
        lib.root_module.addObject(obj);
    }
    // Without libc, compiler-rt also defines `__chkstk`.
    lib.bundle_compiler_rt = true;

    const bare = bareArchiveMemberNames(b, .windows, lib.getEmittedBin(), msvc_runtime.runtime_archive);
    slot.* = bare;
    return bare;
}

/// Adds every MSVC runtime file for `target_name` to `copy`, landing in
/// `dest_dir`.
fn addMsvcRuntimeCopies(
    b: *std.Build,
    copy: *Step.WriteFile,
    dest_dir: []const u8,
    target_name: []const u8,
) void {
    test_fixtures.copy(
        copy,
        msvcRuntimeLib(b, target_name),
        b.pathJoin(&.{ dest_dir, msvc_runtime.runtime_archive }),
    );
    const import_source = msvc_runtime.importLibrarySourceTarget(target_name);
    for (msvc_runtime.import_libraries) |filename| {
        test_fixtures.copy(
            copy,
            b.path(b.pathJoin(&.{ "test/fx/platform/targets", import_source, filename })),
            b.pathJoin(&.{ dest_dir, filename }),
        );
    }
}

/// Puts the C runtime a Windows link needs into a test platform's
/// `platform/targets/<target_name>/` directory. Returns null when the target
/// needs no copy: it is not a Windows target, or it is fx's own checked-in
/// MinGW runtime.
fn copyWindowsRuntimeToTestPlatform(
    b: *std.Build,
    platform_dir: []const u8,
    target_name: []const u8,
) ?*Step {
    if (std.mem.endsWith(u8, target_name, "mingw")) {
        if (std.mem.eql(u8, platform_dir, "fx")) return null;
        return copyMingwRuntimeToTestPlatform(b, platform_dir, target_name);
    }
    if (std.mem.endsWith(u8, target_name, "win")) {
        const copy = b.addWriteFiles();
        addMsvcRuntimeCopies(b, copy, b.pathJoin(&.{ "test", platform_dir, "platform/targets", target_name }), target_name);
        return &copy.step;
    }
    return null;
}

/// All Linux cross-compile targets (musl + glibc)
const linux_cross_targets = musl_cross_targets ++ glibc_cross_targets;

/// The Roc targets with embedded dev objects of their own: the builtins, the
/// Boxy runtime, and, where the target has one, the default platform that
/// `roc build --opt=dev --target=X` links. Each object is compiled for the
/// query `RocTarget.llvmTargetQuery` derives from its target's CPU contract,
/// so it carries exactly the instructions that target declares. The targets
/// that reuse another target's objects (`EmbeddedTargetObjects.forTarget` in
/// src/cli/main.zig) name one with the same CPU contract, architecture and
/// operating system.
const dev_object_targets = [_]roc_target.RocTarget{
    .x64musl,    .x64v1musl,    .arm64musl,  .arm64v1musl,
    .x64glibc,   .x64v1glibc,   .arm64glibc, .arm64v1glibc,
    .wasm32,     .wasm32v1,     .x64win,     .x64v1win,
    .x64mingw,   .x64v1mingw,   .arm64win,   .arm64v1win,
    .arm64mingw, .arm64v1mingw, .x64freebsd, .x64v1freebsd,
    .x64openbsd, .x64v1openbsd, .x64netbsd,  .x64v1netbsd,
    .x64mac,     .x64v1mac,     .arm64mac,   .arm32musl,
    .arm32linux,
};

comptime {
    // A program links the dev objects of its own CPU level: every target in
    // the list has its `v1` twin's objects next to its own, and the twin's
    // query (derived from its contract) is a different CPU.
    for (dev_object_targets) |dev_target| {
        const twin = dev_target.baselineCpuTarget() orelse continue;
        for (dev_object_targets) |listed| {
            if (listed == twin) break;
        } else @compileError("dev object target " ++ @tagName(dev_target) ++
            " has no objects for its v1 twin " ++ @tagName(twin));
    }
}

/// Test platform directories that need host libraries built
const all_test_platform_dirs = [_][]const u8{ "str", "int", "fx", "fx-open", "dylib", "archive", "alloc-count", "box-model-uniqueness" };

fn mustUseLlvm(target: ResolvedTarget) bool {
    return target.result.os.tag == .macos and target.result.cpu.arch == .x86_64;
}

fn isGlibcTestHost(target: ResolvedTarget) bool {
    return target.result.os.tag == .linux and target.result.abi == .gnu;
}

fn testHostNeedsLlvm(target: ResolvedTarget) bool {
    // macOS x86_64 must use the LLVM backend. All Linux test hosts use it too:
    // the symbol-ABI tests need the ELF @export visibility metadata Zig's LLVM
    // backend emits, and glibc hosts additionally rely on LLVM for DCE.
    return mustUseLlvm(target) or target.result.os.tag == .linux;
}

fn testHostNeedsCompilerRt(target: ResolvedTarget) bool {
    return target.result.os.tag == .linux or
        mustUseLlvm(target) or
        (target.result.os.tag == .windows and target.result.cpu.arch == .aarch64);
}

/// Every executable that links the whole compiler emits more `.text` than an
/// ARM32 branch can reach. LLD places range-extension thunks *between* input
/// sections, so a monolithic `.text` leaves it nowhere to put one and the link
/// fails with "InputSection too large for range extension thunk". Splitting per
/// function and per datum gives LLD those insertion points, and lets the final
/// link discard unused compiler code on every target.
///
/// COFF skips function sections: a stripped Zig object built with them puts all
/// of its unwind data in one `.pdata$`/`.xdata$` COMDAT whose key MinGW's libc
/// objects share, so LLD drops the compiler's unwind tables and
/// `CompileTimeHost.windowsX64FailurePoint` cannot unwind host frames.
fn splitCompilerSections(step: *Step.Compile) void {
    if (step.rootModuleTarget().ofmt != .coff) step.link_function_sections = true;
    step.link_data_sections = true;
}

/// Branch Target Identification for the objects Zig compiles into Roc
/// programs (design.md "Branch Target Identification"). Zig has no
/// branch-protection option, so on a target that uses BTI each such object is
/// emitted as LLVM bitcode and compiled by `src/build/bti_object.zig`, which
/// adds the landing pads and the property note while it runs LLVM's code
/// generation. On every other target an object is Zig's own.
const BtiObjects = struct {
    b: *std.Build,
    dependency_source: DependencySource,
    tool: ?*Step.Compile = null,

    /// The object file `obj` contributes to a program. `obj` holds only the
    /// code of its own module, and when it bundles compiler-rt, compiler-rt
    /// as Zig bundles it.
    fn bin(self: *BtiObjects, obj: *Step.Compile) std.Build.LazyPath {
        const resolved = obj.root_module.resolved_target.?;
        if (!roc_target.usesBranchTargetIdentification(resolved.result)) return obj.getEmittedBin();
        const b = self.b;
        std.debug.assert(obj.kind == .obj);
        // The bitcode holds the modules' own code and nothing they link.
        for (moduleGraph(b, obj.root_module)) |module| std.debug.assert(module.link_objects.items.len == 0);
        const compiled = self.compile(obj);
        if (!(obj.bundle_compiler_rt orelse false)) return compiled;
        const merge = b.addSystemCommand(&.{ b.graph.zig_exe, "ld.lld", "-r", "-o" });
        const merged = merge.addOutputFileArg(b.fmt("{s}.o", .{obj.name}));
        merge.addFileArg(compiled);
        merge.addFileArg(self.compile(self.compilerRt(resolved, b.fmt("{s}_compiler_rt", .{obj.name}))));
        return merged;
    }

    /// The static library `lib` contributes to a program. Every module in its
    /// graph is complete when this is called: its code comes from `lib`'s
    /// bitcode, and the files those modules link are carried into the archive,
    /// C and assembly sources compiled with landing pads.
    fn archive(self: *BtiObjects, lib: *Step.Compile) std.Build.LazyPath {
        const resolved = lib.root_module.resolved_target.?;
        if (!roc_target.usesBranchTargetIdentification(resolved.result)) return lib.getEmittedBin();
        const b = self.b;
        std.debug.assert(lib.kind == .lib and lib.linkage == .static);
        // The C and assembly members compile with `lib`'s own settings, so
        // a stripped archive carries no debug information naming the build
        // directory.
        const out = b.addLibrary(.{
            .name = lib.name,
            .root_module = b.createModule(.{
                .target = resolved,
                .optimize = lib.root_module.optimize,
                .strip = lib.root_module.strip,
                .pic = lib.root_module.pic,
                .omit_frame_pointer = lib.root_module.omit_frame_pointer,
                .unwind_tables = lib.root_module.unwind_tables,
            }),
            .linkage = .static,
        });
        out.bundle_compiler_rt = false;
        out.root_module.addObjectFile(self.compile(lib));
        for (moduleGraph(b, lib.root_module)) |module| {
            for (module.link_objects.items) |link_object| switch (link_object) {
                .static_path => |path| out.root_module.addObjectFile(path),
                .other_step => |step| out.root_module.addObjectFile(self.bin(step)),
                .assembly_file => |path| out.root_module.addCSourceFile(.{ .file = path, .flags = &bti_c_flags }),
                .c_source_file => |source| out.root_module.addCSourceFile(.{
                    .file = source.file,
                    .flags = std.mem.concat(b.allocator, []const u8, &.{ source.flags, &bti_c_flags }) catch @panic("OOM"),
                    .language = source.language,
                }),
                .c_source_files => |sources| out.root_module.addCSourceFiles(.{
                    .root = sources.root,
                    .files = sources.files,
                    .flags = std.mem.concat(b.allocator, []const u8, &.{ sources.flags, &bti_c_flags }) catch @panic("OOM"),
                    .language = sources.language,
                }),
                // A static archive holds no system library.
                .system_lib => {},
                .win32_resource_file => unreachable,
            };
        }
        if (lib.bundle_compiler_rt orelse false) {
            out.root_module.addObjectFile(self.compile(self.compilerRt(resolved, b.fmt("{s}_compiler_rt", .{lib.name}))));
        }
        return out.getEmittedBin();
    }

    const bti_c_flags = [_][]const u8{"-mbranch-protection=bti"};

    /// `root` and every module it imports, directly or not. Unlike
    /// `Module.getGraph` this caches nothing, so imports added afterwards
    /// still reach the compilation.
    fn moduleGraph(b: *std.Build, root: *std.Build.Module) []const *std.Build.Module {
        var graph: std.array_hash_map.Auto(*std.Build.Module, void) = .empty;
        graph.put(b.allocator, root, {}) catch @panic("OOM");
        var next: usize = 0;
        while (next < graph.count()) : (next += 1) {
            for (graph.keys()[next].import_table.values()) |imported| graph.put(b.allocator, imported, {}) catch @panic("OOM");
        }
        return graph.keys();
    }

    /// `obj`'s bitcode compiled with landing pads.
    fn compile(self: *BtiObjects, obj: *Step.Compile) std.Build.LazyPath {
        const b = self.b;
        const target = obj.root_module.resolved_target.?.result;
        obj.use_llvm = true;
        std.debug.assert(obj.link_function_sections == obj.link_data_sections);
        const run = b.addRunArtifact(self.toolArtifact());
        run.addArgs(&.{
            roc_target.llvmCpuName(target),
            roc_target.llvmFeatureString(b.allocator, target) catch @panic("OOM"),
            if (obj.root_module.optimize.? == .debug) "none" else "aggressive",
            if (obj.root_module.pic orelse false) "pic" else "static",
            if (obj.link_function_sections) "sections" else "merged",
        });
        run.addFileArg(obj.getEmittedLlvmBc());
        return run.addOutputFileArg(b.fmt("{s}.o", .{obj.name}));
    }

    /// Compiler-rt for `target` as Zig compiles it to bundle into an object.
    fn compilerRt(self: *BtiObjects, target: ResolvedTarget, name: []const u8) *Step.Compile {
        const b = self.b;
        const obj = b.addObject(.{
            .name = name,
            .root_module = compilerRtModule(b, .{
                .target = target,
                .optimize = .fast,
                .strip = true,
                .unwind_tables = programObjectUnwindTables(target),
            }),
        });
        obj.bundle_compiler_rt = false;
        obj.link_function_sections = true;
        obj.link_data_sections = true;
        return obj;
    }

    fn toolArtifact(self: *BtiObjects) *Step.Compile {
        if (self.tool) |tool| return tool;
        const b = self.b;
        const target = hostToolTarget(b, .ReleaseFast);
        const tool = b.addExecutable(.{
            .name = "bti_object",
            .root_module = b.createModule(.{
                .root_source_file = b.path("src/build/bti_object.zig"),
                .target = hostToolTarget(b, .ReleaseFast),
                .optimize = .ReleaseFast,
                .link_libc = true,
                .link_libcpp = true,
            }),
        });
        configureBackend(tool, target);
        const llvm_paths = llvmPaths(b, target, self.dependency_source);
        tool.root_module.addLibraryPath(llvm_paths.lib);
        tool.root_module.addIncludePath(llvm_paths.include);
        addStaticLlvmOptionsToModule(b, tool.root_module, llvm_paths.include);
        // LLVM's compression support calls zstd.
        tool.root_module.linkLibrary(b.dependency("zstd", .{ .target = target, .optimize = .fast }).artifact("zstd"));
        self.tool = tool;
        return tool;
    }
};

fn configureBackend(step: *Step.Compile, target: ResolvedTarget) void {
    if (mustUseLlvm(target)) {
        step.use_llvm = true;
    }
}

const TestHostOptions = struct {
    uses_stack_handler: bool = false,
    /// Extra source files compiled as their own objects and added to the host
    /// archive as separate members, for platforms that test multi-member hosts.
    extra_sources: []const []const u8 = &.{},
    /// C source files compiled as their own objects in the host archive.
    c_sources: []const []const u8 = &.{},
};

/// The dylib host keeps its hosted functions in a second archive member that
/// only the app references, so `run-test-dylib` fails if a link ever stops
/// rooting the hosted symbols it uses (see test/dylib/platform/host_hosted.zig).
fn testPlatformExtraHostSources(platform_dir: []const u8) []const []const u8 {
    if (std.mem.eql(u8, platform_dir, "dylib")) return &.{"test/dylib/platform/host_hosted.zig"};
    return &.{};
}

/// Whether the platform declares isolated-effects inputs, which are a second
/// host archive rooted at its `host_isolated.zig`.
fn testPlatformHasIsolatedHost(platform_dir: []const u8) bool {
    return std.mem.eql(u8, platform_dir, "fx-open");
}

/// The fx host takes one argument Zig passes off the C ABI on arm32 through C
/// (test/fx/platform/host_greeting.c says why).
const fx_host_c_sources: []const []const u8 = &.{"test/fx/platform/host_greeting.c"};

fn testPlatformCSources(platform_dir: []const u8) []const []const u8 {
    if (std.mem.eql(u8, platform_dir, "fx")) return fx_host_c_sources;
    return &.{};
}

fn testPlatformUsesStackHandler(platform_dir: []const u8) bool {
    return std.mem.eql(u8, platform_dir, "fx") or std.mem.eql(u8, platform_dir, "fx-open");
}

fn testPlatformRequiresSectionDceHost(platform_dir: []const u8) bool {
    return std.mem.eql(u8, platform_dir, "dylib") or std.mem.eql(u8, platform_dir, "archive");
}

/// The v1 twin that needs its own test-platform host build.
fn muslBaselineTestTargetName(target_name: []const u8) ?[]const u8 {
    if (std.mem.eql(u8, target_name, "x64musl")) return "x64v1musl";
    if (std.mem.eql(u8, target_name, "arm64musl")) return "arm64v1musl";
    return null;
}

fn testHostNeedsLibc(options: TestHostOptions, target: ResolvedTarget) bool {
    if (!options.uses_stack_handler) return false;

    return switch (target.result.os.tag) {
        .linux,
        .macos,
        .ios,
        .tvos,
        .watchos,
        .visionos,
        .freebsd,
        .dragonfly,
        .netbsd,
        .openbsd,
        => true,
        .freestanding,
        .other,
        .contiki,
        .fuchsia,
        .hermit,
        .managarm,
        .haiku,
        .hurd,
        .illumos,
        .plan9,
        .rtems,
        .serenity,
        .driverkit,
        .maccatalyst,
        .windows,
        .uefi,
        .wiiu,
        .@"switch",
        .gba,
        .psx,
        .tios,
        .ashetos,
        .@"3ds",
        .ps3,
        .ps4,
        .ps5,
        .psp,
        .vita,
        .emscripten,
        .wasi,
        .amdhsa,
        .amdpal,
        .cuda,
        .mesa3d,
        .nvcl,
        .opencl,
        .opengl,
        .vulkan,
        => false,
    };
}

fn isNativeishOrMusl(target: ResolvedTarget) bool {
    return target.result.cpu.arch == builtin.target.cpu.arch and
        target.result.os.tag == builtin.target.os.tag and
        (target.result.abi == builtin.target.abi or target.result.abi.isMusl());
}

const NativeSharedArchiveTarget = struct {
    resolved: ResolvedTarget,
    roc_name: []const u8,
};

fn nativeSharedArchiveTarget(b: *std.Build, target: ResolvedTarget) NativeSharedArchiveTarget {
    if (target.result.os.tag == .linux) {
        const arch = target.result.cpu.arch;
        return if (arch == .x86_64) .{
            .resolved = b.resolveTargetQuery(.{ .cpu_arch = .x86_64, .os_tag = .linux, .abi = .gnu }),
            .roc_name = "x64glibc",
        } else if (arch == .aarch64) .{
            .resolved = b.resolveTargetQuery(.{ .cpu_arch = .aarch64, .os_tag = .linux, .abi = .gnu }),
            .roc_name = "arm64glibc",
        } else .{
            .resolved = target,
            .roc_name = roc_target.RocTarget.fromStdTarget(target.result).toName(),
        };
    }

    return .{
        .resolved = target,
        .roc_name = roc_target.RocTarget.fromStdTarget(target.result).toName(),
    };
}

fn withRocMacosDeploymentTarget(b: *std.Build, target: ResolvedTarget) ResolvedTarget {
    if (target.result.os.tag != .macos) return target;

    return b.resolveTargetQuery(roc_target.macos_deployment.query(target.result.cpu.arch));
}

/// Returns the target query for release builds on the current host.
///
/// `-Dtarget` and `-Dcpu` select the release target, so a packager can trade
/// portability for speed. With neither flag, the defaults are:
/// - Linux: Uses musl for fully static binaries
/// - macOS: Targets `compiler_host.macos_min` and links no file from the host SDK
/// - x86_64 and aarch64: Uses the baseline CPU plus
///   `compiler_host.requiredCpuFeatures`, so a single released binary runs on
///   every CPU docs/supported-systems.md lists for that architecture
///
/// What that floor costs the parts of this binary which aren't declared as
/// dependencies in build.zig.zon:
///
/// - Zig's standard library has no runtime CPU dispatch anywhere. Its vector
///   width is picked at comptime by `std.simd.suggestVectorLength` from
///   `builtin.cpu`: SSE gives 128 bits, AVX2 gives 256, AVX-512 gives 512. So a
///   baseline build halves the width used by `std.mem`, `std.unicode`,
///   `std.crypto.blake3` (which is what `roc bundle` hashes with),
///   `std.compress.flate`, and `std.http.HeadParser`. It does not make them
///   scalar.
/// - musl has no ifunc and no x86_64 string assembly, so it is unaffected.
/// - compiler_rt has no dispatch and nothing above baseline to give up.
/// - Zig string primitives use scalar/word operations and standard-library
///   helpers. Roc SIMD operations go through the compiler's explicit lowering.
///   SHA rounds separately use target-specific assembly with runtime dispatch.
///
/// build.zig.zon carries the same accounting for each declared dependency.
fn getReleaseTargetQuery(b: *std.Build, target: ResolvedTarget) std.Target.Query {
    // A `-Dtarget` triple names the entire target, ABI included, so it replaces
    // every default below.
    if (b.user_input_options.contains("target")) return target.query;

    // `-Dcpu` names only the CPU, so it carries over onto the release ABI
    // defaults rather than replacing them.
    const explicit_cpu = b.user_input_options.contains("cpu");
    var query: std.Target.Query = if (explicit_cpu) target.query else .{};

    // Use musl on Linux for static linking
    if (builtin.target.os.tag == .linux) {
        query.abi = .musl;
    }

    // Without an OS version, Zig sets the minimum macOS to the build machine's
    // exact version, so the binary won't load on older macOS and changes with
    // every runner update. Naming the OS and ABI also stops Zig from reading the
    // host's Xcode SDK: it links its own libSystem.tbd and records its own SDK
    // version instead.
    if (builtin.target.os.tag == .macos) {
        query.os_tag = .macos;
        query.os_version_min = .{ .semver = roc_target.compiler_host.macos_min };
        query.abi = .none;
    }

    if (!explicit_cpu) {
        // An otherwise-empty query means "native CPU", which bakes the build
        // machine's CPU features into the released binary. Pin the CPU model
        // explicitly so releases stay portable.
        const arch = builtin.target.cpu.arch;
        if (arch == .x86_64 or arch == .aarch64) {
            // Baseline x86-64 is the 2003 instruction set, which every x86-64
            // CPU supports. A higher floor makes the binary die of SIGILL
            // before it can print anything on any CPU below that floor: pinning
            // x86_64_v3 requires AVX2 and BMI2, which excludes Intel's Celeron
            // and Pentium Silver lines along with everything pre-Haswell.
            query.cpu_model = .baseline;
            // Baseline aarch64 is armv8.0-a, which every aarch64 device
            // supports; `addSha256Floor` adds the one extension roc requires.
            // Building natively on an armv9 CI runner emitted SVE (plus LSE and
            // RCPC) instructions, which crashed with SIGILL on older phones and
            // Raspberry Pis. On macOS, baseline is apple_m1, i.e. all Apple Silicon.
        }
        addSha256Floor(&query);
    }

    return query;
}

/// `addSha256Floor` applied to the target `zig build` compiles for, unless the
/// query named a CPU model explicitly (`-Dcpu`), in which case the caller's
/// choice stands and `TypeDigestHasher` reports a missing feature at compile
/// time.
///
/// A Debug build for an x86_64 target other than macOS also gets the SHA
/// extension, with the SSSE3 the rounds use (`debugBuildsWithSha`). Debug uses
/// Zig's self-hosted x86_64 backend, which encodes only instructions in the
/// target CPU's feature set, so without the feature such a build has no
/// hardware rounds at all. The feature is added to the generic x86-64 model,
/// which the rounds read as a floor rather than a CPU (`x86_floor` in
/// src/builtins/sha256.zig): the compiler's digests choose rounds with CPUID
/// (`dispatches_at_runtime` in src/base/sha256.zig), so the build runs on
/// CPUs without the extension, and every machine resolves the same target, so
/// CI's shared build is a cache hit on every runner.
fn withSha256Floor(b: *std.Build, target: ResolvedTarget, optimize: std.builtin.OptimizeMode) ResolvedTarget {
    var query = target.query;
    switch (query.cpu_model) {
        .determined_by_arch_os, .baseline => {},
        .native, .explicit => return target,
    }
    addSha256Floor(&query);
    if (optimize == .debug and debugBuildsWithSha(target)) {
        query.cpu_features_add.addFeature(@backingInt(std.Target.x86.Feature.sha));
        query.cpu_features_add.addFeature(@backingInt(std.Target.x86.Feature.ssse3));
    }
    return b.resolveTargetQuery(query);
}

/// `target` without the SHA-256 instructions `withSha256Floor` adds, for the
/// native builtins objects. Those objects run on the machine running `roc`
/// (the interpreter host links them), whose CPU the floor does not promise,
/// and the `Crypto` builtins compress with the SHA-256 instructions exactly
/// when their object is compiled with them (see `Rounds` in
/// src/builtins/sha256.zig). A `-Dcpu` choice stands, as it does for
/// `withSha256Floor`.
fn withoutSha256Floor(b: *std.Build, target: ResolvedTarget) ResolvedTarget {
    var query = target.query;
    switch (query.cpu_model) {
        .determined_by_arch_os, .baseline => {},
        .native, .explicit => return target,
    }
    switch (roc_target.classifyCpuArch(target.result.cpu.arch)) {
        .x86_64 => query.cpu_features_add.removeFeature(@backingInt(std.Target.x86.Feature.sha)),
        .aarch64 => query.cpu_features_add.removeFeature(@backingInt(std.Target.aarch64.Feature.sha2)),
        .aarch64_be, .arm, .wasm32, .other => return target,
    }
    return b.resolveTargetQuery(query);
}

/// Whether a Debug build for `target` gets the x86 SHA extension and SSSE3:
/// every x86_64 target but macOS, whose Intel Macs compute digests with the
/// portable rounds (`uses_software_rounds` in src/base/sha256.zig). The
/// answer depends on the target alone, never on the machine running the
/// build, so a build one machine makes for another resolves the same target.
fn debugBuildsWithSha(target: ResolvedTarget) bool {
    return target.result.cpu.arch == .x86_64 and target.result.os.tag != .macos;
}

/// Roc's zstd, built without the decoders for formats older than zstd 0.8. A
/// package never uses those formats, and their decoders ignore the window limit
/// `unbundle` sets.
fn zstdDependency(b: *std.Build, target: ResolvedTarget, optimize: OptimizeMode) *Dependency {
    return b.dependency("zstd", .{
        .target = target,
        .optimize = optimize,
        .@"legacy-support" = @as(usize, 0),
    });
}

/// The target for everything that is compiled to run on this machine during
/// the build: tools, generators and their tests. It is this machine's OS and
/// ABI at the CPU the default target gets, baseline x86-64 with the Debug
/// floor of `withSha256Floor`, rather than the CPU `b.graph.host` detected.
///
/// Zig keys each compilation on its target CPU, so a tool compiled for the
/// detected CPU is a cache miss on a machine with a different one, and so is
/// every step that consumes what the tool generates: `builtin_compiler` bakes
/// the builtins most test binaries embed. CI compiles on one runner and tests
/// on others, and x86_64 runners do not all have the same CPU, so those test
/// jobs recompiled the tools and most test binaries instead of reusing them.
/// ci/tidy.zig bans compiling for `b.graph.host` for that reason.
///
/// Other architectures keep the detected CPU with the floor `withSha256Floor`
/// adds, as the default target does. On aarch64 the floor is what lets the
/// tools hash at all, and it does not depend on detection finding the `sha2`
/// extension: Zig's detection on Windows reports a generic CPU without it even
/// on CPUs that have it.
fn hostToolTarget(b: *std.Build, optimize: OptimizeMode) ResolvedTarget {
    const query: std.Target.Query = if (builtin.target.cpu.arch == .x86_64) .{ .cpu_model = .baseline } else .{};
    return withSha256Floor(b, b.resolveTargetQuery(query), optimize);
}

/// Raise a compiler target's CPU floor to include the instructions the compiler
/// needs beyond the architecture baseline: SHA-256 on aarch64, and nothing on
/// other architectures (see `compiler_host.requiredCpuFeatures` in
/// src/target/mod.zig for why). A `-Dcpu` that omits the feature fails to
/// compile `Sha256` rather than silently getting a slower binary. x86_64 Debug
/// builds carry their SHA extension as a floor, in `withSha256Floor`.
fn addSha256Floor(query: *std.Target.Query) void {
    const arch = query.cpu_arch orelse builtin.target.cpu.arch;
    query.cpu_features_add.addFeatureSet(roc_target.compiler_host.requiredCpuFeatures(arch));
}

const TestsSummaryStep = struct {
    step: *Step,
    run: *Step.Run,
    mutable_reports: std.Build.LazyPath,
    producers: std.StringHashMapUnmanaged(void) = .empty,
    serialize_runs: bool = false,
    last_run: ?*Step = null,
    /// Set by `finish`, after which the summary's argument list ends in the
    /// passthrough separator and no further report can be counted.
    finished: bool = false,

    fn create(b: *std.Build, test_filters: []const []const u8, forced_passes: usize) *TestsSummaryStep {
        const self = b.allocator.create(TestsSummaryStep) catch @panic("OOM");
        const run = buildChecksRun(b, "tests-summary");
        run.addArg(b.fmt("{d}", .{forced_passes}));
        run.addArg(b.fmt("{d}", .{test_filters.len}));
        run.addArgs(test_filters);
        const mutable_reports = b.addWriteFiles();
        mutable_reports.mode = .tmp;
        self.* = .{ .step = &run.step, .run = run, .mutable_reports = mutable_reports.getDirectory() };
        return self;
    }

    fn setRunSerialization(self: *TestsSummaryStep) void {
        self.serialize_runs = true;
    }

    /// `name` labels the run's report: the test binary's name, or the suite's
    /// name when the binary holds several suites.
    fn addRun(self: *TestsSummaryStep, run_step: *Step, name: []const u8) void {
        const run: *Step.Run = @fieldParentPtr("step", run_step);
        const b = run.step.owner;
        if (self.finished) std.debug.panic("test report producer registered after its summary finished: {s}", .{name});
        const entry = self.producers.getOrPut(b.allocator, name) catch @panic("OOM");
        if (entry.found_existing) std.debug.panic("duplicate test report producer: {s}", .{name});
        const basename = b.fmt("{s}.tsv", .{name});
        // Test runs always execute because they accept dynamic passthrough.
        // Each summary owns a temporary destination so concurrent invocations
        // never mutate the same report. Retain an immutable copy only after
        // the test writer succeeds, before the summary reads its contents.
        run.addDirectoryArg2(self.mutable_reports, .{
            .prefix = "--roc-test-report-dir=",
            .make_absolute = true,
        });
        run.addArg(b.fmt("--roc-test-report-name={s}", .{basename}));
        const retained_reports = b.addWriteFiles();
        const report = retained_reports.addCopyFile(self.mutable_reports.path(b, basename), basename);
        retained_reports.step.dependOn(run_step);
        self.run.addArg(name);
        self.run.addFileArg(report);
        if (self.serialize_runs) {
            if (self.last_run) |last_run| run_step.dependOn(last_run);
            self.last_run = run_step;
        }
        self.step.dependOn(run_step);
    }

    /// End the report list: arguments after the separator are passthrough
    /// filters, so every report must be added before this.
    fn finish(self: *TestsSummaryStep) void {
        self.finished = true;
        self.run.addArg("--");
        self.run.addPassthruArgs();
    }
};

/// One environment variable, applied identically to both runs of a test suite.
const TestSuiteEnv = struct {
    key: []const u8,
    value: []const u8,
};

/// Everything that differs between the Zig test suites registered with
/// `TestsSummaryStep`. Anything not expressible here is applied uniformly by
/// `TestSuiteRegistry.register`. If a suite ever needs a knob that is missing
/// (a working directory, `has_side_effects`, ...), add a field here rather than
/// hand-wiring that one suite at its call site -- see the note on `register`.
const TestSuiteSpec = struct {
    /// Suffix appended to `run-test-zig-`. This is also the MiniCI job name in
    /// `src/build/minici.zig`, so it must stay stable.
    step_suffix: []const u8,
    /// Description for the public `run-test-zig-<step_suffix>` step.
    description: []const u8,
    /// The test binary. Both runs execute this one `Step.Compile`, so it is
    /// compiled once no matter which step was asked for.
    compile: *Step.Compile,
    /// Extra edges both runs need: copied host libraries, installed prebuilt
    /// apps, the `roc` CLI, and so on. These are build work, so `build-test-zig`
    /// depends on them as well.
    deps: []const *Step = &.{},
    /// Environment variables both runs need.
    env: []const TestSuiteEnv = &.{},
    /// Whether a bare `zig build` should also build this test binary.
    default_step: bool = false,
    /// Run in the prepared fixture tree, which the suite only reads, with
    /// `--roc-scratch-root=<dir>` naming a private directory for its writes.
    fixture_root: bool = false,
    /// Run in an empty private directory, removed when the build finishes,
    /// for suites that write files into their working directory.
    scratch_cwd: bool = false,
    /// For a suite whose `compile` also holds other suites' tests: the prefix
    /// of the fully qualified names of this suite's tests. Both runs execute
    /// only those tests.
    namespace: ?[]const u8 = null,
    /// Which inventory lists this suite: a per-module suite comes from the
    /// module inventory in `src/build/modules.zig`; every other suite must be
    /// listed in `src/build/zig_test_suites.zig`, which says where CI runs it.
    inventory: enum { module_tests, zig_test_suites } = .zig_test_suites,
};

/// Configures Roc's registered Zig unit tests to use Zig's stock runner with
/// stack-trace capture controlled by `-Ddebug-gpa-traces`, and `page_size_max`
/// from shim_io.
const UnitTestRunner = struct {
    path: std.Build.LazyPath,
    build_options: *std.Build.Module,
    zig_default_test_runner: *std.Build.Module,
    /// Where the runner reads its `page_size_max` from. A test whose root
    /// already imports shim_io gets this instance in its place.
    shim_io: *std.Build.Module,

    fn configure(self: UnitTestRunner, compile: *Step.Compile) void {
        compile.root_module.addImport("build_options", self.build_options);
        compile.root_module.addImport("zig_default_test_runner", self.zig_default_test_runner);
        compile.root_module.addImport("shim_io", self.shim_io);
        compile.test_runner = .{
            .path = self.path,
            .mode = runnerMode(compile),
        };
    }

    /// Keep in sync with `std.Build.addRunArtifact` and Zig's stock test
    /// runner. These backends use the simple exit-code protocol; all others
    /// use `std.zig.Server`.
    fn runnerMode(compile: *Step.Compile) @FieldType(Step.Compile.TestRunner, "mode") {
        if (compile.use_llvm == false) {
            const arch = compile.rootModuleTarget().cpu.arch;
            return if (arch == .aarch64 or
                arch == .aarch64_be or
                arch == .powerpc or
                arch == .powerpcle or
                arch == .powerpc64 or
                arch == .powerpc64le or
                arch == .riscv64) .simple else .server;
        }
        return .server;
    }
};

/// Owns every cross-cutting edge a Zig test suite needs, so that a suite is
/// wired up in exactly one call.
///
/// The failure this type exists to prevent: on Windows `TestsSummaryStep`
/// chains its registered runs (see `setRunSerialization`) so that test binaries
/// start one at a time. If a granular `run-test-zig-<suite>` step is pointed at
/// the *same* `Step.Run` that the chain owns, it inherits the entire prefix of
/// that chain. `run-test-zig-minici` is a std-only suite of ~11 string-parsing
/// tests; wired that way it re-ran 41 unrelated test binaries and took 441s
/// instead of ~2s. MiniCI runs each granular step as its own `zig build`
/// process, so it replayed that prefix once per affected job -- which is what
/// pushed the Windows CI job past its two-hour limit.
///
/// `register` builds *both* runs from one spec, so the summary's run and the
/// public step's run can neither be the same object nor drift apart in their
/// configuration. `assertGranularTestStepsAreIsolated` re-checks the finished
/// graph, in case a suite is ever wired by hand anyway.
const TestSuiteRegistry = struct {
    b: *std.Build,
    summary: *TestsSummaryStep,
    build_test_zig_step: *Step,
    unit_test_runner: UnitTestRunner,
    /// Non-null only while the test-wiring check is enumerating test binaries.
    wiring_run: ?*Step.Run,
    /// Args forwarded from `zig build -- <args>`, e.g. `--test-filter`.
    run_args: []const []const u8,
    /// Whether the build is configured for arm32 Linux, so that its suites
    /// join the steps `arm32_unit` names.
    targets_arm32_linux: bool,

    fn register(self: TestSuiteRegistry, spec: TestSuiteSpec) void {
        const b = self.b;

        if (spec.inventory == .zig_test_suites and zig_test_suites.find(spec.step_suffix) == null) {
            std.debug.panic("run-test-zig-{s} is not listed in src/build/zig_test_suites.zig", .{spec.step_suffix});
        }

        self.unit_test_runner.configure(spec.compile);

        // Build-side wiring, uniform for every suite. `deps` are built here
        // too: left to the run steps alone, each MiniCI shard compiled them
        // (the fx suite's host libraries) instead of reusing `build-ci`.
        self.build_test_zig_step.dependOn(&spec.compile.step);
        for (spec.deps) |dep| self.build_test_zig_step.dependOn(dep);
        if (spec.default_step) b.default_step.dependOn(&spec.compile.step);
        // A compile shared by several suites is enumerated once.
        if (self.wiring_run) |wiring| {
            if (!runHasArtifactArg(wiring, spec.compile)) wiring.addArtifactArg(spec.compile);
        }

        // Two runs over one compile. Only the summary's run joins the
        // serialization chain (currently enabled only on Windows); the public
        // step gets a run with no chain edges.
        self.summary.addRun(&self.configuredRun(spec).step, if (spec.namespace != null) spec.step_suffix else spec.compile.name);

        const public_step = b.step(
            b.fmt("run-test-zig-{s}", .{spec.step_suffix}),
            spec.description,
        );
        public_step.dependOn(&self.configuredRun(spec).step);
        if (self.targets_arm32_linux) {
            if (arm32_unit.stepFor(spec.step_suffix)) |name| b.top_level_steps.get(name).?.step.dependOn(public_step);
        }
    }

    /// Both runs are produced by this one function from one spec, so there is
    /// never a second copy of the configuration to fall out of sync.
    fn configuredRun(self: TestSuiteRegistry, spec: TestSuiteSpec) *Step.Run {
        const run = if (spec.compile.rootModuleTarget().cpu.arch == .arm) addArm32Run(self.b, spec.compile) else self.b.addRunArtifact(spec.compile);
        if (spec.namespace) |namespace| {
            run.setName(self.b.fmt("run test {s} {s}", .{ spec.compile.name, spec.step_suffix }));
            run.addArg(self.b.fmt("--roc-test-suite={s}", .{namespace}));
        }
        if (self.run_args.len != 0) run.addArgs(self.run_args);
        run.addPassthruArgs();
        for (spec.env) |entry| run.setEnvironmentVariable(entry.key, entry.value);
        for (spec.deps) |dep| run.step.dependOn(dep);
        if (spec.fixture_root) {
            run.setCwd(test_fixtures.cachedRoot(spec.deps));
            run.addDirectoryArg2(test_fixtures.scratchDirectory(), .{ .prefix = "--roc-scratch-root=", .make_absolute = true });
        }
        if (spec.scratch_cwd) run.setCwd(test_fixtures.scratchDirectory());
        return run;
    }
};

/// Runs a binary built for arm32 Linux: directly on an arm32 host, and
/// elsewhere under qemu-arm-static on the arm32 CPU floor.
fn addArm32Run(b: *std.Build, compile: *Step.Compile) *Step.Run {
    if (builtin.cpu.arch == .arm) return b.addRunArtifact(compile);
    const run = b.addSystemCommand(&.{ "qemu-arm-static", "-cpu", "cortex-a9" });
    run.setName(b.fmt("run {s} under qemu-arm-static", .{compile.name}));
    run.producer = compile;
    run.addArtifactArg(compile);
    if (compile.kind == .@"test") run.enableTestRunnerMode();
    // Puts the child processes that tests start on the CPU floor too.
    run.setEnvironmentVariable("QEMU_CPU", "cortex-a9");
    // A 16 KiB page size, as a Raspberry Pi 5 kernel reports, so base's
    // page-size test can fail here.
    run.setEnvironmentVariable("QEMU_PAGESIZE", "16384");
    // Zig's startup code raises the stack limit to the size the binary asks
    // for, but qemu's main stack keeps the size it started with.
    if (compile.stack_size) |size| run.setEnvironmentVariable("QEMU_STACK_SIZE", b.fmt("{d}", .{size}));
    run.has_side_effects = true;
    return run;
}

fn runHasArtifactArg(run: *Step.Run, artifact: *Step.Compile) bool {
    for (run.argv.items) |arg| {
        if (arg == .artifact and arg.artifact.artifact == artifact) return true;
    }
    return false;
}

/// The relocatable loader's unit tests, for `target`.
fn addRelocatableLoaderTest(b: *std.Build, target: ResolvedTarget, optimize: OptimizeMode, filters: []const []const u8) *Step.Compile {
    return b.addTest(.{
        .name = "relocatable_loader",
        .root_module = b.createModule(.{
            .root_source_file = b.path("vendor/relocatable_loader/mod.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
        }),
        .filters = filters,
    });
}

/// The helper the `base` module's stack overflow tests run as a child process.
fn addStackOverflowTestHelper(b: *std.Build, roc_modules: modules.RocModules, target: ResolvedTarget, optimize: OptimizeMode) *Step.Compile {
    const exe = b.addExecutable(.{
        .name = "stack_overflow_test_helper",
        .root_module = b.createModule(.{
            .root_source_file = b.path("test/stack_overflow_test_helper.zig"),
            .target = target,
            .optimize = optimize,
            // stack_overflow.zig uses std.c.write/fork/pipe; Zig 0.16 requires explicit link_libc.
            .link_libc = true,
        }),
    });
    exe.root_module.addImport("base", roc_modules.base);
    exe.root_module.addImport("sljmp", roc_modules.sljmp);
    exe.root_module.addImport("shim_io", createShimIoModule(b));
    roc_modules.addModuleDependencies(exe, .base);
    return exe;
}

/// Build step that checks for forbidden patterns in the type checker code.
///
/// During type checking, we NEVER do string or byte comparisons because:
/// 1. They take linear time, which can cause performance issues
/// 2. They are brittle to changes that type-checking should not be sensitive to
///
/// Instead, we always compare indices - either into node stores or to interned string indices.
/// This step enforces that rule by failing the build if `std.mem.` is found in src/canonicalize/, src/check/, src/layout/, or src/eval/.
const CheckTypeCheckerPatternsStep = struct {
    fn create(b: *std.Build) *Step.Run {
        return buildChecksRun(b, "check-type-checker-patterns");
    }
};

/// Build step that checks for @enumFromInt(0) usage in all .zig files.
///
/// We forbid @enumFromInt(0) because it hides bugs and makes them harder to debug.
/// If we need a placeholder value that we believe will never be read, we should
/// use `undefined` instead - that way our intent is clear, and it can fail in a
/// more obvious way if our assumption is incorrect.
const CheckEnumFromIntZeroStep = struct {
    fn create(b: *std.Build) *Step.Run {
        return buildChecksRun(b, "check-enum-from-int-zero");
    }
};

/// Build step that checks for unused variable suppression patterns.
///
/// In this codebase, we don't use `_ = variable;` to suppress unused variable warnings.
/// Instead, we delete the unused variable/argument and update all call sites as necessary.
const CheckUnusedSuppressionStep = struct {
    fn create(b: *std.Build) *Step.Run {
        return buildChecksRun(b, "check-unused-suppression");
    }
};

/// Build step that checks for deleted post-check architecture APIs being reintroduced.
///
/// This enforces the cor-style lowering contract:
/// - no output/canonicalization layer in post-check lowering
/// - no workspace/source-var remapping layer in monotype
/// - no canonical-source specialization lookup in compilation stages
const CheckPostcheckArchitectureStep = struct {
    fn create(b: *std.Build) *Step.Run {
        return buildChecksRun(b, "check-postcheck-architecture");
    }
};

/// Build step that fails when tracked snapshots differ from the freshly regenerated
/// output. Detects whether the build root is backed by Git or JJ and invokes the
/// matching diff command directly. This deliberately avoids shelling out through
/// `sh -c`, which is not available on Windows (it fails to spawn with FileNotFound).
const CheckSnapshotDiffStep = struct {
    fn create(b: *std.Build) *Step.Run {
        return buildChecksRun(b, "check-snapshot-diff");
    }
};

/// Build step that checks for @panic and std.debug.panic usage in interpreter and builtins.
///
/// In Roc's design philosophy, compile-time errors become runtime errors with helpful messages.
/// Users can run apps despite errors, and we provide actionable feedback. Using @panic unwinds
/// the stack and prevents showing helpful error messages.
///
/// Additionally, in WASM builds, @panic compiles to the `unreachable` instruction with no
/// message output, making debugging impossible. All runtime code must use roc_ops.crash()
/// to ensure error messages are properly displayed.
const CheckPanicStep = struct {
    fn create(b: *std.Build) *Step.Run {
        return buildChecksRun(b, "check-panic-usage");
    }
};

/// Build step that requires every `unreachable` under src/ to carry a
/// same-line comment naming the invariant that makes the case impossible.
const CheckUnreachableRationaleStep = struct {
    fn create(b: *std.Build) *Step.Run {
        return buildChecksRun(b, "check-unreachable-rationale");
    }
};

/// Build step that checks for global stdio usage in CLI code.
///
/// The CLI code uses a context-based I/O pattern where stdout/stderr are accessed
/// through `ctx.io.stdout()` and `ctx.io.stderr()`. This prepares for Zig's upcoming
/// I/O interface changes where I/O is passed through functions (like Allocator).
///
/// This step enforces that pattern by failing the build if direct global stdio
/// access is found in src/cli/main.zig.
const CheckCliGlobalStdioStep = struct {
    fn create(b: *std.Build) *Step.Run {
        return buildChecksRun(b, "check-cli-global-stdio");
    }
};

/// Build step that parses kcov JSON output and prints coverage summary.
/// Used by the `coverage` build step to report parser code coverage statistics.
const CoverageSummaryStep = struct {
    fn create(b: *std.Build, dir: []const u8, exe: []const u8) *Step.Run {
        return createWithOptions(b, dir, exe, "PARSER", 28.0);
    }
    fn createWithOptions(b: *std.Build, dir: []const u8, exe: []const u8, label: []const u8, minimum: f64) *Step.Run {
        const run = buildChecksRun(b, "coverage-summary");
        run.addArgs(&.{ dir, exe, label, b.fmt("{d}", .{minimum}) });
        return run;
    }
};

const CheckTestAssetCoverageStep = struct {
    fn create(b: *std.Build) *Step.Run {
        return buildChecksRun(b, "check-test-asset-coverage-inner");
    }
};

/// Separate processes are essential: ASLR-dependent data can remain stable
/// across multiple bakes within a single process.
const CheckBuiltinBakeReproducibleStep = struct {
    fn create(b: *std.Build, exe: *Step.Compile) *Step.Run {
        const inputs = b.addWriteFiles();
        const sources = inputs.addCopyDirectory(b.path("src/build/roc"), "roc", .{});
        const compare = buildChecksRun(b, "check-builtin-bake-reproducible");
        for (0..3) |index| {
            const bake = b.addRunArtifact(exe);
            bake.addFileArg(sources.path(b, "Builtin.roc"));
            for ([_][]const u8{ "Builtin.bin", "builtin_indices.zig", "Builtin.artifact.bin" }) |name| {
                // Distinct declared output names produce distinct Run keys.
                // Identical keys could reuse one process's output three times,
                // defeating this ASLR reproducibility check.
                compare.addFileArg(bake.addOutputFileArg(b.fmt("bake-{d}-{s}", .{ index, name })));
            }
        }
        return compare;
    }
};

/// Size budget for echo.wasm, the browser compiler on www.roc-lang.org. The website
/// rejects a module over Cloudflare's 25 MiB asset limit (`MAX_ASSET_SIZE` in
/// roc-lang/www.roc-lang.org `ci_scripts/prepare_compiler_wasm.mjs`). The website
/// measures after `wasm-opt -Oz`, which in practice only shrinks the module (by about
/// 10%), so checking the raw ReleaseSmall build against the full limit is conservative
/// and needs no Binaryen in CI.
const echo_wasm_size_budget: u64 = 26_214_400;

/// Fails when a wasm module exceeds its size budget, and warns from 90% of it.
const CheckWasmSizeStep = struct {
    fn create(b: *std.Build, compile: *Step.Compile, budget: u64, budget_name: []const u8) *Step.Run {
        const run = buildChecksRun(b, "wasm-size-budget");
        run.addFileArg(compile.getEmittedBin());
        run.addArgs(&.{ b.fmt("{d}", .{budget}), budget_name });
        return run;
    }
};

const BuiltinCompilerRun = struct {
    exe: *Step.Compile,
    run: *Step.Run,
    builtin_bin: std.Build.LazyPath,
    builtin_indices_zig: std.Build.LazyPath,
    builtin_artifact_bin: std.Build.LazyPath,
};

/// zstd frames of the builtin blobs, for browser modules that must stay under the
/// website's asset size limit. A root module opts in with
/// `pub const roc_compressed_builtins = @import("compressed_builtins");` and calls
/// `compiled_builtins.decompress()` before compiling. Level 9 takes about a second
/// even with the Debug zstd of default builds; levels 18+ save another 1 MB but take
/// tens of seconds there, on the critical path of the wasm compile.
fn addCompressedBuiltins(
    b: *std.Build,
    compress_exe: *Step.Compile,
    builtin_compiler: BuiltinCompilerRun,
    builtin_roc: std.Build.LazyPath,
) *std.Build.Module {
    const files = b.addWriteFiles();
    const inputs = [_]struct { std.Build.LazyPath, []const u8 }{
        .{ builtin_compiler.builtin_bin, "Builtin.bin.zst" },
        .{ builtin_roc, "Builtin.roc.zst" },
        .{ builtin_compiler.builtin_artifact_bin, "Builtin.artifact.bin.zst" },
    };
    for (inputs) |input| {
        const compress = b.addRunArtifact(compress_exe);
        compress.addFileArg(input[0]);
        const output = compress.addOutputFileArg(input[1]);
        compress.addArg("9");
        _ = files.addCopyFile(output, input[1]);
    }
    const source = files.add("compressed_builtins.zig",
        \\pub const builtin_bin = @embedFile("Builtin.bin.zst");
        \\pub const builtin_source = @embedFile("Builtin.roc.zst");
        \\pub const builtin_artifact_bin = @embedFile("Builtin.artifact.bin.zst");
        \\
    );
    return b.createModule(.{ .root_source_file = source });
}

fn createAndRunBuiltinCompiler(
    b: *std.Build,
    roc_modules: modules.RocModules,
    flag_enable_tracy: ?[]const u8,
    roc_files: []const []const u8,
) BuiltinCompilerRun {
    // Build and run the compiler
    const builtin_compiler_exe = b.addExecutable(.{
        .name = "builtin_compiler",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/builtin_compiler/main.zig"),
            .target = hostToolTarget(b, .debug), // this runs at build time on the *host* machine!
            // Kept Debug deliberately: this exe publishes + serializes the
            // builtin CheckedModuleArtifact (a few seconds of Debug run), but building
            // it ReleaseFast would optimize the whole check/eval closure (incl. the
            // large checked_artifact.zig), adding far more `zig build` wall-clock than
            // the one-time bake run saves. Debug compile + Debug bake is the faster total.
            .optimize = .debug,
            // ctx.CoreCtx reads env vars via std.c.getenv; Zig 0.16 requires
            // link_libc=true on any compile unit that references std.c.*.
            // (add_tracy below also sets this when tracy is enabled.)
            .link_libc = true,
        }),
    });
    configureBackend(builtin_compiler_exe, b.graph.host);

    // Add only the minimal modules needed for parsing/checking
    builtin_compiler_exe.root_module.addImport("base", roc_modules.base);
    builtin_compiler_exe.root_module.addImport("collections", roc_modules.collections);
    builtin_compiler_exe.root_module.addImport("types", roc_modules.types);
    builtin_compiler_exe.root_module.addImport("parse", roc_modules.parse);
    builtin_compiler_exe.root_module.addImport("can", roc_modules.can);
    builtin_compiler_exe.root_module.addImport("check", roc_modules.check);
    builtin_compiler_exe.root_module.addImport("reporting", roc_modules.reporting);
    builtin_compiler_exe.root_module.addImport("builtins", roc_modules.builtins);

    // The builtin compiler publishes the Builtin module to a CheckedModuleArtifact
    // and must run the same compile-time finalizer the runtime uses (Builtin has
    // compile-time roots that must be evaluated into its ConstStore). The finalizer
    // and its interpreter dependencies live in the eval module, but the eval
    // module's root imports `compiled_builtins` (this compiler's own output). The
    // finalizer's own transitive closure does NOT touch `compiled_builtins`, so it
    // is added here as a standalone module rooted at compile_time_finalization.zig.
    const comptime_finalizer_module = b.createModule(.{
        .root_source_file = b.path("src/eval/compile_time_finalization.zig"),
        .target = hostToolTarget(b, .debug),
        .optimize = .debug,
        .link_libc = true,
        .imports = &.{
            .{ .name = "base", .module = roc_modules.base },
            .{ .name = "build_options", .module = roc_modules.build_options },
            .{ .name = "backend", .module = roc_modules.backend },
            .{ .name = "builtins", .module = roc_modules.builtins },
            .{ .name = "can", .module = roc_modules.can },
            .{ .name = "check", .module = roc_modules.check },
            .{ .name = "collections", .module = roc_modules.collections },
            .{ .name = "layout", .module = roc_modules.layout },
            .{ .name = "lir", .module = roc_modules.lir },
            .{ .name = "roc_target", .module = roc_modules.roc_target },
            .{ .name = "static_data", .module = roc_modules.static_data },
            .{ .name = "sljmp", .module = roc_modules.sljmp },
            .{ .name = "value_rules", .module = roc_modules.value_rules },
            .{ .name = "boxy_runtime", .module = roc_modules.boxy_runtime },
            .{ .name = "vendor_relocatable_loader", .module = roc_modules.vendor_relocatable_loader },
        },
    });
    // The interpreter's hosted-call trampoline is hand-written assembly; attach
    // it so the finalizer's interpreter links (arch-guarded, empty on wasm).
    comptime_finalizer_module.addAssemblyFile(b.path("src/eval/host_trampoline.S"));
    builtin_compiler_exe.root_module.addImport("comptime_finalizer", comptime_finalizer_module);

    // Add tracy support (required by parse/can/check modules)
    add_tracy(b, roc_modules.build_options, builtin_compiler_exe, b.graph.host, false, flag_enable_tracy);

    // Run the builtin compiler to generate .bin files in zig-out/builtins/
    const run_builtin_compiler = b.addRunArtifact(builtin_compiler_exe);

    // Add all .roc files as explicit file inputs so Zig's cache tracks them
    for (roc_files) |roc_path| {
        run_builtin_compiler.addFileArg(b.path(roc_path));
    }

    const builtin_bin = run_builtin_compiler.addOutputFileArg("Builtin.bin");
    const builtin_indices_zig = run_builtin_compiler.addOutputFileArg("builtin_indices.zig");
    const builtin_artifact_bin = run_builtin_compiler.addOutputFileArg("Builtin.artifact.bin");

    return .{
        .exe = builtin_compiler_exe,
        .run = run_builtin_compiler,
        .builtin_bin = builtin_bin,
        .builtin_indices_zig = builtin_indices_zig,
        .builtin_artifact_bin = builtin_artifact_bin,
    };
}

/// The Boxy unit entries built for `exe` (`compile.boxy_embedded_units`):
/// the Builtin module's unit for the target `exe` runs on
/// (src/build/builtin_unit.zig, design.md "Embedded Units").
const EmbeddedBuiltinUnits = struct {
    /// The table `exe` carries when it embeds units, built by a Debug host
    /// tool: what the compiler emits does not depend on how the compiler
    /// itself was built, so the tool need not be `exe`.
    table: std.Build.LazyPath,
    /// The tool compiled as `exe` is (its target, its optimize mode), which
    /// checks that the entry `exe` builds is the table's. Null when this
    /// machine cannot run code for `exe`'s target.
    verifier: ?*Step.Compile,
};

/// The Builtin unit tool compiled for `target` in `optimize` mode: the
/// compiler's own lowering, ARC and backend modules.
fn addBuiltinUnitTool(
    b: *std.Build,
    roc_modules: modules.RocModules,
    write_compiled_builtins: *Step.WriteFile,
    name: []const u8,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    tracy: ?[]const u8,
) *Step.Compile {
    const lowering_policy = createLoweringPolicyModule(b, roc_modules);
    const tool = b.addExecutable(.{
        .name = name,
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/builtin_unit.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
            .imports = &.{
                .{ .name = "backend", .module = roc_modules.backend },
                .{ .name = "compile", .module = roc_modules.compile },
                .{ .name = "compiler_identity", .module = roc_modules.compiler_identity },
                .{ .name = "eval", .module = roc_modules.eval },
                .{ .name = "roc_target", .module = roc_modules.roc_target },
                .{ .name = "lowering_policy", .module = lowering_policy },
            },
        }),
    });
    tool.root_module.addImport("shim_io", createShimIoModule(b));
    configureBackend(tool, target);
    add_tracy(b, roc_modules.build_options, tool, target, false, tracy);
    tool.step.dependOn(&write_compiled_builtins.step);
    return tool;
}

/// The CLI's lowering policy (`src/cli/lowering_policy.zig`) as a module of
/// its own, for the tools outside the CLI that lower as it does.
fn createLoweringPolicyModule(b: *std.Build, roc_modules: modules.RocModules) *std.Build.Module {
    return b.createModule(.{
        .root_source_file = b.path("src/cli/lowering_policy.zig"),
        .imports = &.{
            .{ .name = "base", .module = roc_modules.base },
            .{ .name = "check", .module = roc_modules.check },
            .{ .name = "lir", .module = roc_modules.lir },
            .{ .name = "postcheck", .module = roc_modules.postcheck },
            .{ .name = "backend", .module = roc_modules.backend },
            .{ .name = "builtins", .module = roc_modules.builtins },
            .{ .name = "compile", .module = roc_modules.compile },
            .{ .name = "eval", .module = roc_modules.eval },
            .{ .name = "roc_target", .module = roc_modules.roc_target },
        },
    });
}

/// The CLI's install manifest parser (`src/cli/install.zig`) as a standalone
/// module so fuzzers can exercise `parseManifest` without pulling the CLI.
fn createInstallModule(b: *std.Build, roc_modules: modules.RocModules) *std.Build.Module {
    return b.createModule(.{
        .root_source_file = b.path("src/cli/install.zig"),
        .imports = &.{
            .{ .name = "base", .module = roc_modules.base },
            .{ .name = "ctx", .module = roc_modules.ctx },
            .{ .name = "unbundle", .module = roc_modules.unbundle },
        },
    });
}

/// Link into `exe` the table of Boxy unit entries it carries: the table a
/// Debug host tool builds when `embed` is set, an empty table otherwise. The
/// table is an object of its own; `exe`'s compilation waits for it, so
/// embedding puts the tool's compilation and run on the path to `exe`. The
/// build graph reruns the tool whenever the compiler's modules, the baked
/// Builtin, or the compiler identity change, and reuses its table otherwise.
fn linkEmbeddedBuiltinUnits(
    b: *std.Build,
    roc_modules: modules.RocModules,
    write_compiled_builtins: *Step.WriteFile,
    exe: *Step.Compile,
    tracy: ?[]const u8,
    embed: bool,
) EmbeddedBuiltinUnits {
    const target = exe.root_module.resolved_target.?;
    const optimize = exe.root_module.optimize orelse .debug;
    const target_name = roc_target.RocTarget.fromStdTarget(target.result).toName();
    // Kept Debug for the same reason the builtin compiler is: optimizing the
    // compiler's modules a second time costs far more than a Debug run of
    // them saves.
    const host_target = hostToolTarget(b, .debug);
    const table_tool = addBuiltinUnitTool(b, roc_modules, write_compiled_builtins, "builtin_unit", host_target, .debug, tracy);
    const run = b.addRunArtifact(table_tool);
    // A developer-diagnostic variable must not change what the build embeds.
    run.clearEnvironment();
    const table = run.addOutputFileArg("builtin_units.bin");
    run.addArg(target_name);
    const host = b.graph.host.result;
    const runs_here = std.zig.system.getExternalExecutor(b.graph.io, &target.result, .{
        .host_cpu_arch = host.cpu.arch,
        .host_os_tag = host.os.tag,
        .link_libc = true,
        .link_mode = if (target.result.abi.isMusl()) .static else .dynamic,
    }) == .native;
    const units: EmbeddedBuiltinUnits = .{
        .table = table,
        .verifier = if (runs_here) addBuiltinUnitTool(b, roc_modules, write_compiled_builtins, "builtin_unit_verifier", target, optimize, tracy) else null,
    };
    const files = b.addWriteFiles();
    const source = if (embed) source: {
        _ = files.addCopyFile(units.table, "builtin_units.bin");
        // A read-only section of its own keeps the table, whose type is
        // sentinel-terminated, out of the linker's mergeable strings.
        const section = switch (target.result.ofmt) {
            .elf => "roc_units",
            .macho => "__TEXT,__roc_units",
            .coff => ".rocunit",
            .c, .hex, .plan9, .raw, .spirv, .wasm => std.debug.panic("roc runs on no {s} target", .{@tagName(target.result.ofmt)}),
        };
        break :source files.add("embedded_builtin_units.zig", b.fmt(
            \\const table = @embedFile("builtin_units.bin");
            \\export const roc_embedded_boxy_units: [table.len:0]u8 align(4096) linksection("{s}") = table.*;
            \\export const roc_embedded_boxy_units_len: usize = table.len;
            \\
        , .{section}));
    } else files.add("embedded_builtin_units.zig",
        \\export const roc_embedded_boxy_units: [0:0]u8 align(4096) = .{};
        \\export const roc_embedded_boxy_units_len: usize = 0;
        \\
    );
    const object = b.addObject(.{
        .name = "roc_embedded_builtin_units",
        .root_module = b.createModule(.{
            .root_source_file = source,
            .target = target,
            .optimize = optimize,
        }),
    });
    configureBackend(object, target);
    exe.root_module.addObject(object);
    return units;
}

fn createTestPlatformHostLib(
    b: *std.Build,
    name: []const u8,
    host_path: []const u8,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    roc_modules: modules.RocModules,
    strip: bool,
    omit_frame_pointer: ?bool,
    options: TestHostOptions,
) *Step.Compile {
    const host_target = withRocMacosDeploymentTarget(b, target);
    const lib = b.addLibrary(.{
        .name = name,
        .linkage = .static,
        .root_module = b.createModule(.{
            .root_source_file = b.path(host_path),
            .target = host_target,
            .optimize = optimize,
            .strip = strip,
            .omit_frame_pointer = omit_frame_pointer,
            // These archives are linked into Roc-produced ELF outputs without
            // a Zig runtime; keep safe-mode stack probes out of that ABI.
            .stack_check = if (isGlibcTestHost(host_target)) false else null,
            .pic = true, // Enable Position Independent Code for PIE compatibility
            // Only linked so host code can set up stack overflow handling.
            .link_libc = testHostNeedsLibc(options, host_target),
        }),
    });
    configureBackend(lib, host_target);
    if (testHostNeedsLlvm(host_target)) {
        // The symbol-ABI platform tests depend on the visibility declared in
        // @export options: default-visibility host functions are public shared
        // library exports, while hidden runtime and hosted symbols are internal
        // link inputs. Zig's LLVM backend emits that ELF visibility metadata.
        lib.use_llvm = true;
    }
    for (options.c_sources) |source| lib.root_module.addCSourceFile(.{ .file = b.path(source) });
    for (options.extra_sources) |source| {
        const obj = b.addObject(.{
            .name = b.fmt("{s}_{s}", .{ name, std.fs.path.stem(source) }),
            .root_module = b.createModule(.{
                .root_source_file = b.path(source),
                .target = host_target,
                .optimize = optimize,
                .strip = strip,
                .omit_frame_pointer = omit_frame_pointer,
                .stack_check = if (isGlibcTestHost(host_target)) false else null,
                .pic = true,
            }),
        });
        configureBackend(obj, host_target);
        if (testHostNeedsLlvm(host_target)) obj.use_llvm = true;
        obj.link_function_sections = true;
        obj.link_data_sections = true;
        lib.root_module.addObject(obj);
    }
    if (options.uses_stack_handler) {
        lib.root_module.addImport("base", roc_modules.base);
        const crash_handlers = b.createModule(.{
            .root_source_file = b.path("test/host_crash_handlers.zig"),
            .target = host_target,
            .optimize = optimize,
        });
        crash_handlers.addImport("base", roc_modules.base);
        lib.root_module.addImport("host_crash_handlers", crash_handlers);
    }
    lib.root_module.addImport("builtins", roc_modules.builtins);
    lib.root_module.addImport("build_options", roc_modules.build_options);
    lib.root_module.addImport("host_alloc", roc_modules.host_alloc);
    lib.root_module.addImport("vendor_parse_float", roc_modules.vendor_parse_float);
    lib.root_module.addImport("vendor_ryu", roc_modules.vendor_ryu);
    lib.root_module.addImport("shim_io", createShimIoModule(b));
    // Bundle compiler_rt when generated host object code may call compiler_rt
    // routines that are not supplied by the OS libraries. Linux and x86_64
    // macOS LLVM builds can emit symbols like __zig_probe_stack; ARM64 Windows
    // Zig code can emit stack-protector calls to __stack_chk_fail.
    lib.bundle_compiler_rt = testHostNeedsCompilerRt(host_target);
    // Per-function/data sections so symbol-ABI links can strip unused host code.
    lib.link_function_sections = true;
    lib.link_data_sections = true;

    return lib;
}

/// Test platforms own their startup inputs. Build musl's self-relocating
/// entrypoint from the pinned Zig toolchain rather than vendoring another
/// architecture-specific binary beside the ordinary crt1 objects.
fn muslStaticPieStartup(b: *std.Build, target: ResolvedTarget) std.Build.LazyPath {
    const arch = @tagName(target.result.cpu.arch);
    const obj = b.addObject(.{
        .name = b.fmt("rcrt1_{s}", .{arch}),
        .root_module = b.createModule(.{
            .target = target,
            .optimize = .small,
            .pic = true,
            .link_libc = true,
            .stack_protector = false,
        }),
    });
    obj.root_module.addCSourceFile(.{
        .file = std.Build.LazyPath.zig_lib.path(b, "libc/musl/crt/rcrt1.c"),
        .flags = &.{ "-std=c99", "-D_GNU_SOURCE", "-ffreestanding", "-fno-builtin", "-fvisibility=hidden" },
    });
    for ([_][]const u8{
        b.fmt("libc/musl/arch/{s}", .{arch}),
        "libc/musl/arch/generic",
        "libc/musl/src/internal",
        "libc/musl/src/include",
    }) |path| obj.root_module.addIncludePath(std.Build.LazyPath.zig_lib.path(b, path));
    return obj.getEmittedBin();
}

/// LLVM's libunwind as a static library, built from the sources the pinned
/// Zig toolchain ships, one per target. The fx test platform links it on
/// musl targets for a DWARF unwinder that, like the ones real hosts link,
/// finds the executable's call frame information through `PT_GNU_EH_FRAME`
/// and accepts the call frame information of code loaded at run time. Null on
/// 32-bit Arm, where libunwind reads the Arm EHABI's tables instead, which no
/// Roc code has.
fn llvmLibunwind(b: *std.Build, target: ResolvedTarget) ?std.Build.LazyPath {
    if (target.result.cpu.arch.isArm()) return null;
    const S = struct {
        var built: std.StringHashMapUnmanaged(std.Build.LazyPath) = .empty;
    };
    const key = target.result.zigTriple(b.allocator) catch @panic("OOM");
    if (S.built.get(key)) |path| return path;
    const lib = b.addLibrary(.{
        .name = b.fmt("unwind_{s}", .{@tagName(target.result.cpu.arch)}),
        .linkage = .static,
        .root_module = b.createModule(.{
            .target = target,
            .optimize = .ReleaseSmall,
            .pic = true,
            .link_libc = true,
            .stack_protector = false,
        }),
    });
    lib.root_module.addIncludePath(std.Build.LazyPath.zig_lib.path(b, "libunwind/include"));
    const common = [_][]const u8{ "-D_LIBUNWIND_IS_NATIVE_ONLY", "-D_LIBUNWIND_HIDE_SYMBOLS", "-funwind-tables", "-fno-exceptions", "-Wno-bitwise-conditional-parentheses" };
    lib.root_module.addCSourceFiles(.{
        .root = std.Build.LazyPath.zig_lib.path(b, "libunwind/src"),
        .files = &.{ "UnwindLevel1.c", "UnwindLevel1-gcc-ext.c" },
        .flags = &(common ++ [_][]const u8{"-std=c99"}),
    });
    lib.root_module.addCSourceFiles(.{
        .root = std.Build.LazyPath.zig_lib.path(b, "libunwind/src"),
        .files = &.{"libunwind.cpp"},
        .flags = &(common ++ [_][]const u8{ "-std=c++17", "-fno-rtti", "-nostdinc++" }),
    });
    lib.root_module.addCSourceFiles(.{
        .root = std.Build.LazyPath.zig_lib.path(b, "libunwind/src"),
        .files = &.{ "UnwindRegistersSave.S", "UnwindRegistersRestore.S" },
        .flags = &common,
    });
    const path = FixArchivePaddingStep.create(b, lib.getEmittedBin());
    S.built.put(b.allocator, key, path) catch @panic("OOM");
    return path;
}

/// The `crt0.o` an OpenBSD default-platform executable starts from: `_start`,
/// which hands the process to libc's `_csu_finish` and then `main`, and the
/// `.note.openbsd.ident` the kernel requires. Built from the OpenBSD sources
/// the pinned Zig toolchain ships, as Zig builds its own OpenBSD `Scrt0.o`.
fn openBsdStartup(b: *std.Build, target: ResolvedTarget, target_name: []const u8) std.Build.LazyPath {
    // Roc's OpenBSD targets are all x86_64, whose csu directory is `amd64`.
    if (target.result.cpu.arch != .x86_64) @panic("OpenBSD default-platform startup is only built for x86_64");
    const obj = b.addObject(.{
        .name = b.fmt("openbsd_crt0_{s}", .{target_name}),
        .root_module = b.createModule(.{
            .target = target,
            .optimize = .small,
            .strip = true,
            .pic = true,
            // For the OpenBSD libc headers the sources include.
            .link_libc = true,
            .stack_protector = false,
        }),
    });
    for ([_][]const u8{ "crt0.c", "crtbegin.c" }) |file| {
        obj.root_module.addCSourceFile(.{
            .file = std.Build.LazyPath.zig_lib.path(b, b.pathJoin(&.{ "libc/openbsd/lib/csu", file })),
            .flags = &.{"-w"},
        });
    }
    for ([_][]const u8{
        "libc/openbsd/lib/csu",
        "libc/openbsd/lib/csu/amd64",
    }) |path| obj.root_module.addIncludePath(std.Build.LazyPath.zig_lib.path(b, path));
    return obj.getEmittedBin();
}

/// The stub `libc.so` an OpenBSD default-platform executable links against
/// in place of a sysroot (see src/default_platform/openbsd_libc_stub.zig).
fn openBsdLibcStub(b: *std.Build, target: ResolvedTarget) std.Build.LazyPath {
    const lib = b.addLibrary(.{
        // Unversioned, so the soname, and the executable's DT_NEEDED, is `libc.so`.
        .name = "c",
        .linkage = .dynamic,
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/default_platform/openbsd_libc_stub.zig"),
            .target = target,
            .optimize = .small,
            .strip = true,
            .pic = true,
            .single_threaded = true,
        }),
    });
    return lib.getEmittedBin();
}

/// Builds a test platform host library and sets up a step to copy it to the target-specific directory.
/// Returns the final step for dependency wiring.
fn buildAndCopyTestPlatformHostLib(
    b: *std.Build,
    platform_dir: []const u8,
    target: ResolvedTarget,
    target_name: []const u8,
    optimize: OptimizeMode,
    roc_modules: modules.RocModules,
    strip: bool,
    omit_frame_pointer: ?bool,
) *Step {
    const options = TestHostOptions{
        .uses_stack_handler = testPlatformUsesStackHandler(platform_dir),
        .extra_sources = testPlatformExtraHostSources(platform_dir),
        .c_sources = testPlatformCSources(platform_dir),
    };
    // The dylib/archive tests assert that unused hosted symbols and their
    // canary data are removed by the final link. Zig Debug emits host objects
    // with one monolithic .text and default-visible exports, so those tests
    // need optimized host objects with hidden symbols and per-section output.
    const host_optimize: OptimizeMode = if (testPlatformRequiresSectionDceHost(platform_dir)) .small else optimize;

    const lib = createTestPlatformHostLib(
        b,
        b.fmt("test_platform_{s}_host_{s}", .{ platform_dir, target_name }),
        b.pathJoin(&.{ "test", platform_dir, "platform/host.zig" }),
        target,
        host_optimize,
        roc_modules,
        strip,
        omit_frame_pointer,
        options,
    );
    const baseline_target_name = muslBaselineTestTargetName(target_name);
    const baseline_lib = if (baseline_target_name) |name| createTestPlatformHostLib(
        b,
        b.fmt("test_platform_{s}_host_{s}", .{ platform_dir, name }),
        b.pathJoin(&.{ "test", platform_dir, "platform/host.zig" }),
        b.resolveTargetQuery(roc_target.RocTarget.fromString(name).?.llvmTargetQuery()),
        host_optimize,
        roc_modules,
        strip,
        omit_frame_pointer,
        options,
    ) else null;

    // The dylib platform produces a Windows DLL, and a DLL only exposes symbols
    // that carry dllexport storage. Unlike ELF/Mach-O shared objects (which
    // export all global symbols by default), a static host .lib linked into a
    // DLL exports nothing unless its `export fn` API (e.g. roc_run_app) is
    // marked dllexport. `-fdll-export-fns` emits the needed `.drectve /EXPORT:`
    // directives that lld-link honors, without exporting bundled compiler_rt.
    if (target.result.os.tag == .windows and std.mem.eql(u8, platform_dir, "dylib")) {
        lib.dll_export_fns = true;
    }

    // Use correct filename for target platform
    const host_filename = if (target.result.os.tag == .windows) "host.lib" else "libhost.a";
    const archive_path = b.pathJoin(&.{ "test", platform_dir, "platform/targets", target_name, host_filename });
    const baseline_archive_path = if (baseline_target_name) |name|
        b.pathJoin(&.{ "test", platform_dir, "platform/targets", name, host_filename })
    else
        null;

    const copy_step = b.addWriteFiles();
    const host_archive = if (target.result.os.tag == .windows)
        lib.getEmittedBin()
    else
        FixArchivePaddingStep.create(b, lib.getEmittedBin());
    test_fixtures.copy(copy_step, host_archive, archive_path);
    if (target.result.os.tag == .linux and target.result.abi.isMusl()) {
        const startup = muslStaticPieStartup(b, target);
        test_fixtures.copy(copy_step, startup, b.pathJoin(&.{ "test", platform_dir, "platform/targets", target_name, "rcrt1.o" }));
        if (baseline_target_name) |name| {
            test_fixtures.copy(copy_step, startup, b.pathJoin(&.{ "test", platform_dir, "platform/targets", name, "rcrt1.o" }));
        }
        if (std.mem.eql(u8, platform_dir, "fx")) if (llvmLibunwind(b, target)) |unwinder| {
            test_fixtures.copy(copy_step, unwinder, b.pathJoin(&.{ "test", platform_dir, "platform/targets", target_name, "libunwind.a" }));
            if (baseline_target_name) |name| {
                test_fixtures.copy(copy_step, unwinder, b.pathJoin(&.{ "test", platform_dir, "platform/targets", name, "libunwind.a" }));
            }
        };
    }
    if (testPlatformHasIsolatedHost(platform_dir)) {
        const isolated_filename = if (target.result.os.tag == .windows) "isolated_host.lib" else "isolated_libhost.a";
        const isolated_host_path = b.pathJoin(&.{ "test", platform_dir, "platform/host_isolated.zig" });
        const isolated_targets = [_]?struct { name: []const u8, target: ResolvedTarget }{
            .{ .name = target_name, .target = target },
            if (baseline_target_name) |name| .{
                .name = name,
                .target = b.resolveTargetQuery(roc_target.RocTarget.fromString(name).?.llvmTargetQuery()),
            } else null,
        };
        for (isolated_targets) |maybe_isolated| {
            const isolated = maybe_isolated orelse continue;
            const isolated_lib = createTestPlatformHostLib(
                b,
                b.fmt("test_platform_{s}_isolated_host_{s}", .{ platform_dir, isolated.name }),
                isolated_host_path,
                isolated.target,
                host_optimize,
                roc_modules,
                strip,
                omit_frame_pointer,
                options,
            );
            const isolated_archive = if (target.result.os.tag == .windows)
                isolated_lib.getEmittedBin()
            else
                FixArchivePaddingStep.create(b, isolated_lib.getEmittedBin());
            test_fixtures.copy(copy_step, isolated_archive, b.pathJoin(&.{ "test", platform_dir, "platform/targets", isolated.name, isolated_filename }));
        }
    }
    if (baseline_archive_path) |path| {
        const baseline_archive = if (target.result.os.tag == .windows)
            baseline_lib.?.getEmittedBin()
        else
            FixArchivePaddingStep.create(b, baseline_lib.?.getEmittedBin());
        test_fixtures.copy(copy_step, baseline_archive, path);

        inline for (.{ "crt1.o", "libc.a" }) |runtime_filename| {
            test_fixtures.copy(
                copy_step,
                b.path(b.pathJoin(&.{ "test/fx/platform/targets", target_name, runtime_filename })),
                b.pathJoin(&.{ "test", platform_dir, "platform/targets", baseline_target_name.?, runtime_filename }),
            );
        }
    }

    return &copy_step.step;
}

/// A wasm host fixture built as a relocatable .wasm object (not an archive):
/// surgical linking operates on a single relocatable object with
/// linking/reloc sections.
const WasmHostObject = struct {
    name: []const u8,
    root_source_file: []const u8,
    imports: []const std.Build.Module.Import,
    /// Whether the host contributes weak compiler-rt symbols, as production
    /// Rust hosts do; wasm LLD must resolve these against Roc's strong
    /// builtins definitions.
    bundle_compiler_rt: bool,
    /// Fixture paths that each receive a copy of the object.
    dest_paths: []const []const u8,
};

fn buildAndCopyWasmHostObject(
    b: *std.Build,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    strip: bool,
    omit_frame_pointer: ?bool,
    host: WasmHostObject,
) *Step {
    const obj = b.addObject(.{
        .name = host.name,
        .root_module = b.createModule(.{
            .root_source_file = b.path(host.root_source_file),
            .target = target,
            .optimize = optimize,
            .strip = strip,
            .omit_frame_pointer = omit_frame_pointer,
            .pic = true,
            .imports = host.imports,
        }),
    });
    configureBackend(obj, target);
    // Per-function/data sections so wasm final-link DCE can strip unused host code.
    obj.link_function_sections = true;
    obj.link_data_sections = true;
    obj.bundle_compiler_rt = host.bundle_compiler_rt;

    const copy_step = b.addWriteFiles();
    for (host.dest_paths) |dest_path| test_fixtures.copy(copy_step, obj.getEmittedBin(), dest_path);
    return &copy_step.step;
}

// Workaround for Zig bug https://codeberg.org/ziglang/zig/issues/30572
const FixArchivePaddingStep = struct {
    fn create(b: *std.Build, input: std.Build.LazyPath) std.Build.LazyPath {
        const run = buildChecksRun(b, "fix-archive-padding");
        run.addFileArg(input);
        const output = run.addOutputFileArg("libhost.a");
        run.expectExitCode(0);
        return output;
    }
};

/// The file of a runtime object programs link: an `addBuiltinsObject` or
/// `addBoxyRuntimeObject` compile that bundles compiler-rt on 32-bit Arm.
///
/// compiler-rt defines the EHABI32 personality routines there with empty
/// bodies. libgcc's `__aeabi_unwind_cpp_pr1` and `pr2` are weak, so in a static
/// link the empty ones could win, and libgcc's unwinder could not leave any
/// frame of the program, the host's own included. The routines become weak
/// imports: the unwinder's are used, and a host without one still links.
///
/// `bin` is the object as the build otherwise produces it.
fn runtimeObjectBin(b: *std.Build, obj: *Step.Compile, bin: std.Build.LazyPath) std.Build.LazyPath {
    if (obj.root_module.resolved_target.?.result.cpu.arch != .arm) return bin;
    const run = buildChecksRun(b, "import-unwind-personality");
    run.addFileArg(bin);
    const output = run.addOutputFileArg(obj.out_filename);
    run.expectExitCode(0);
    return output;
}

const PrintBuildSuccessStep = struct {
    fn create(b: *std.Build) *Step.Run {
        return buildChecksRun(b, "print-build-success");
    }
};

/// Host outputs available before copying platform-local fixture inputs.
const TestPlatformSteps = struct {
    wasm32: *Step,
    wasm32v1: *Step,
    /// For each of `all_test_platform_dirs`, the step producing that
    /// platform's host for the `roc` under test's own Roc target (and its
    /// `v1` twin), or null when `-Dplatform` filtered the platform out.
    native: [all_test_platform_dirs.len]?*Step,

    fn nativeHost(self: TestPlatformSteps, platform_dir: []const u8) ?*Step {
        for (all_test_platform_dirs, self.native) |dir, step| {
            if (std.mem.eql(u8, dir, platform_dir)) return step;
        }
        std.debug.panic("not a test platform: {s}", .{platform_dir});
    }
};

/// Fixture platforms that reuse another platform's host targets. The prepared
/// fixture trees receive private copies, so the checkout is never modified.
const FixtureTargetAlias = struct {
    source: []const u8,
    destination: []const u8,
    has_checked_in_inputs: bool = true,
    /// The targets the destination's tests build for. `.test_host` covers
    /// every target with the OS and architecture of the `roc` under test,
    /// which is all a default `roc build` or `roc run` can select.
    reach: enum { every_target, test_host } = .test_host,
    /// Targets a test names explicitly with `--target`.
    explicit_targets: []const []const u8 = &.{},
};

const fixture_target_aliases = [_]FixtureTargetAlias{
    .{ .reach = .every_target, .has_checked_in_inputs = false, .source = "test/wasm/platform/targets", .destination = "test/wasm/static-lib-platform/targets" },
    .{ .reach = .every_target, .has_checked_in_inputs = false, .source = "test/wasm/platform/targets", .destination = "test/wasm/field_default_root_order/platform/targets" },
    .{ .reach = .every_target, .has_checked_in_inputs = false, .source = "test/wasm/platform/targets", .destination = "test/wasm/target_config_not_constant/platform/targets" },
    .{ .reach = .every_target, .has_checked_in_inputs = false, .source = "test/wasm/platform/targets", .destination = "test/wasm/target_config_memory_size_invalid/platform/targets" },
    .{ .reach = .every_target, .has_checked_in_inputs = false, .source = "test/wasm/platform/targets", .destination = "test/wasm/issue_12554_reserved_low_memory/platform/targets" },
    .{ .reach = .every_target, .has_checked_in_inputs = false, .source = "test/wasm/platform/targets", .destination = "test/wasm/reserved_low_memory_no_maximum/platform/targets" },
    .{ .reach = .every_target, .has_checked_in_inputs = false, .source = "test/wasm/platform/targets", .destination = "test/wasm/target_config_unknown_field/platform/targets" },
    .{ .reach = .every_target, .has_checked_in_inputs = false, .source = "test/wasm/platform/targets", .destination = "test/wasm/stack_first_maximum_memory_too_large/platform/targets" },
    .{ .source = "test/fx/platform/targets", .destination = "test/hosted_nominal_return/platform/targets" },
    .{ .has_checked_in_inputs = false, .source = "test/dylib/platform/targets", .destination = "test/missing-host-symbol/platform/targets", .explicit_targets = &.{"x64musl"} },
    .{ .source = "test/fx/platform/targets", .destination = "test/cli/issue_9864_static_dispatch_package_nominal/platform/targets" },
    .{ .source = "test/str/platform/targets", .destination = "test/cli/issue_11693_nominal_boxing/targets" },
    .{ .source = "test/str/platform/targets", .destination = "test/cli/issue_11220_required_main_host_entry/platform/targets" },
    .{ .source = "test/fx/platform/targets", .destination = "test/cli/issue_9731_nominal_for_clause/platform/targets" },
    .{ .source = "test/fx/platform/targets", .destination = "test/cli/issue_10379_custom_encoder_field_state/platform/targets" },
};

fn selectFixtureTargetAliases(b: *std.Build, target: ResolvedTarget, platform_filter: ?[]const u8) []const TestFixturePlan.Alias {
    var host_targets: std.ArrayList([]const u8) = .empty;
    for (std.enums.values(roc_target.RocTarget)) |candidate| {
        if (candidate.toOsTag() == target.result.os.tag and candidate.toCpuArch() == target.result.cpu.arch) {
            host_targets.append(b.allocator, candidate.toName()) catch @panic("OOM");
        }
    }

    var selected: std.ArrayList(TestFixturePlan.Alias) = .empty;
    const filtered_source = if (platform_filter) |filter| b.fmt("test/{s}/platform/targets", .{filter}) else null;
    for (fixture_target_aliases) |alias| {
        if (filtered_source) |source| {
            if (!std.mem.eql(u8, alias.source, "test/wasm/platform/targets") and !std.mem.eql(u8, alias.source, source)) continue;
        }
        const targets: ?[]const []const u8 = switch (alias.reach) {
            .every_target => null,
            .test_host => std.mem.concat(b.allocator, []const u8, &.{ host_targets.items, alias.explicit_targets }) catch @panic("OOM"),
        };
        selected.append(b.allocator, .{
            .source = alias.source,
            .destination = alias.destination,
            .has_checked_in_inputs = alias.has_checked_in_inputs,
            .targets = targets,
        }) catch @panic("OOM");
    }
    return selected.items;
}

fn setupTestPlatforms(
    b: *std.Build,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    roc_modules: modules.RocModules,
    build_test_hosts_step: *Step,
    strip: bool,
    omit_frame_pointer: ?bool,
    platform_filter: ?[]const u8,
    host_only: bool,
) TestPlatformSteps {
    // Compile and copy host fixtures through ordinary build dependencies.
    const prepared_hosts_step = build_test_hosts_step;
    const native_target_name = roc_target.RocTarget.fromStdTarget(target.result).toName();

    // Matrix targets already have a baseline host below. Avoid competing
    // native and cross producers for the same fixture path.
    const native_in_matrix = for (linux_cross_targets ++ windows_cross_targets) |cross_target| {
        if (std.mem.eql(u8, native_target_name, cross_target.name)) break true;
    } else false;
    var native_hosts: [all_test_platform_dirs.len]?*Step = @splat(null);

    // Build native hosts only when the cross-target matrix does not cover them.
    for (if (native_in_matrix) &.{} else &all_test_platform_dirs, 0..) |platform_dir, platform_index| {
        if (platform_filter) |filter| {
            if (!std.mem.eql(u8, platform_dir, filter)) continue;
        }
        const copy_step = buildAndCopyTestPlatformHostLib(
            b,
            platform_dir,
            target,
            native_target_name,
            optimize,
            roc_modules,
            strip,
            omit_frame_pointer,
        );
        prepared_hosts_step.dependOn(copy_step);
        native_hosts[platform_index] = copy_step;
    }

    // Cross-compile for all Linux targets. `roc build` selects the host
    // platform's native target by default, which is commonly x64glibc even
    // when this Zig build compiles the `roc` binary as native-musl.
    for (linux_cross_targets) |cross_target| {
        if (host_only and (cross_target.query.os_tag != target.result.os.tag or cross_target.query.cpu_arch != target.result.cpu.arch)) {
            continue;
        }
        const cross_resolved_target = b.resolveTargetQuery(cross_target.query);
        const zig_runtime = if (cross_target.zig_runtime.len != 0) zigLibcRuntime(b, cross_target) else null;

        for (all_test_platform_dirs, 0..) |platform_dir, platform_index| {
            if (platform_filter) |filter| {
                if (!std.mem.eql(u8, platform_dir, filter)) continue;
            }
            if (!cross_target.listedBy(platform_dir)) continue;
            if (zig_runtime) |dir| {
                const copy_runtime = b.addWriteFiles();
                for (cross_target.zig_runtime) |file_name| {
                    test_fixtures.copy(copy_runtime, dir.path(b, file_name), b.pathJoin(&.{ "test", platform_dir, "platform/targets", cross_target.name, file_name }));
                }
                prepared_hosts_step.dependOn(&copy_runtime.step);
            }
            if (cross_target.int_start_files.len != 0 and !std.mem.eql(u8, platform_dir, "int")) {
                const copy_start_files = b.addWriteFiles();
                for (cross_target.int_start_files) |file_name| {
                    test_fixtures.copy(
                        copy_start_files,
                        b.path(b.pathJoin(&.{ "test/int/platform/targets", cross_target.name, file_name })),
                        b.pathJoin(&.{ "test", platform_dir, "platform/targets", cross_target.name, file_name }),
                    );
                }
                prepared_hosts_step.dependOn(&copy_start_files.step);
            }
            const copy_step = buildAndCopyTestPlatformHostLib(
                b,
                platform_dir,
                cross_resolved_target,
                cross_target.name,
                optimize,
                roc_modules,
                strip,
                omit_frame_pointer,
            );
            prepared_hosts_step.dependOn(copy_step);
            if (std.mem.eql(u8, cross_target.name, native_target_name)) native_hosts[platform_index] = copy_step;

            // Allocation-sensitive test platforms declare fx's musl runtime
            // objects as link inputs; copy them alongside their host library
            // rather than committing more copies of the same binaries.
            if ((std.mem.eql(u8, platform_dir, "alloc-count") or std.mem.eql(u8, platform_dir, "box-model-uniqueness")) and std.mem.endsWith(u8, cross_target.name, "musl")) {
                const copy_musl_runtime = b.addWriteFiles();
                test_fixtures.copy(
                    copy_musl_runtime,
                    b.path(b.pathJoin(&.{ "test/fx/platform/targets", cross_target.name, "crt1.o" })),
                    b.pathJoin(&.{ "test", platform_dir, "platform/targets", cross_target.name, "crt1.o" }),
                );
                test_fixtures.copy(
                    copy_musl_runtime,
                    b.path(b.pathJoin(&.{ "test/fx/platform/targets", cross_target.name, "libc.a" })),
                    b.pathJoin(&.{ "test", platform_dir, "platform/targets", cross_target.name, "libc.a" }),
                );
                prepared_hosts_step.dependOn(&copy_musl_runtime.step);
            }
        }
    }

    // Cross-compile for Windows targets
    for (windows_cross_targets) |cross_target| {
        if (host_only and (cross_target.query.os_tag != target.result.os.tag or cross_target.query.cpu_arch != target.result.cpu.arch)) {
            continue;
        }
        const cross_resolved_target = b.resolveTargetQuery(cross_target.query);

        for (all_test_platform_dirs, 0..) |platform_dir, platform_index| {
            if (platform_filter) |filter| {
                if (!std.mem.eql(u8, platform_dir, filter)) continue;
            }
            const copy_step = buildAndCopyTestPlatformHostLib(
                b,
                platform_dir,
                cross_resolved_target,
                cross_target.name,
                optimize,
                roc_modules,
                strip,
                omit_frame_pointer,
            );
            prepared_hosts_step.dependOn(copy_step);
            if (std.mem.eql(u8, cross_target.name, native_target_name)) native_hosts[platform_index] = copy_step;

            // Windows targets link only what the platform declares, so each
            // one needs its C runtime alongside its host library.
            if (copyWindowsRuntimeToTestPlatform(b, platform_dir, cross_target.name)) |copy_runtime| {
                prepared_hosts_step.dependOn(copy_runtime);
            }
        }
    }

    // Build the wasm test platform host as a relocatable .wasm object for surgical linking
    const wasm_target = b.resolveTargetQuery(.{ .cpu_arch = .wasm32, .os_tag = .freestanding, .abi = .none });
    const test_host_imports: []const std.Build.Module.Import = &.{
        .{ .name = "builtins", .module = roc_modules.builtins },
        .{ .name = "build_options", .module = roc_modules.build_options },
        .{ .name = "host_alloc", .module = roc_modules.host_alloc },
    };
    const wasm_host_step = buildAndCopyWasmHostObject(b, wasm_target, optimize, strip, omit_frame_pointer, .{
        .name = "host",
        .root_source_file = "test/wasm/platform/host.zig",
        .imports = test_host_imports,
        .bundle_compiler_rt = true,
        .dest_paths = &.{"test/wasm/platform/targets/wasm32/host.wasm"},
    });
    const wasm_v1_host_step = buildAndCopyWasmHostObject(b, b.resolveTargetQuery(roc_target.RocTarget.wasm32v1.llvmTargetQuery()), optimize, strip, omit_frame_pointer, .{
        .name = "host",
        .root_source_file = "test/wasm/platform/host.zig",
        .imports = test_host_imports,
        .bundle_compiler_rt = true,
        .dest_paths = &.{"test/wasm/platform/targets/wasm32v1/host.wasm"},
    });
    if (!host_only) {
        prepared_hosts_step.dependOn(wasm_host_step);
        prepared_hosts_step.dependOn(wasm_v1_host_step);
    }
    const host_alloc_imports: []const std.Build.Module.Import = &.{
        .{ .name = "host_alloc", .module = roc_modules.host_alloc },
    };
    if (!host_only) {
        // A wasm host which owns a compiler-rt-spelled symbol with strong
        // binding, as stable Rust hosts must when they implement an intrinsic by
        // hand. Roc's sealed object must not expose or resolve against this symbol.
        prepared_hosts_step.dependOn(buildAndCopyWasmHostObject(b, wasm_target, optimize, strip, omit_frame_pointer, .{
            .name = "strong_intrinsic_host",
            .root_source_file = "test/wasm/issue_10827_strong_intrinsic_host/platform/wasm_host.zig",
            .imports = host_alloc_imports,
            .bundle_compiler_rt = false,
            .dest_paths = &.{"test/wasm/issue_10827_strong_intrinsic_host/platform/targets/wasm32/host.wasm"},
        }));
        // The minimal wasm host shared by the `exports:` fixtures, whose platform
        // headers differ only in what they declare in that field.
        prepared_hosts_step.dependOn(buildAndCopyWasmHostObject(b, wasm_target, optimize, strip, omit_frame_pointer, .{
            .name = "exports_fixture_host",
            .root_source_file = "test/wasm/issue_10951_wasm_exports/wasm_host.zig",
            .imports = host_alloc_imports,
            .bundle_compiler_rt = false,
            .dest_paths = &.{
                "test/wasm/issue_10951_wasm_exports/missing_exports/platform/targets/wasm32/host.wasm",
                "test/wasm/issue_10951_wasm_exports/unknown_export/platform/targets/wasm32/host.wasm",
                "test/wasm/issue_10951_wasm_exports/empty_exports/platform/targets/wasm32/host.wasm",
            },
        }));

        // A wasm host that imports the app's hosted function from the embedder
        // with a signature that disagrees with the app's.
        prepared_hosts_step.dependOn(buildAndCopyWasmHostObject(b, wasm_target, optimize, strip, omit_frame_pointer, .{
            .name = "import_conflict_host",
            .root_source_file = "test/wasm/wasm_import_conflict/wasm_host.zig",
            .imports = host_alloc_imports,
            .bundle_compiler_rt = false,
            .dest_paths = &.{"test/wasm/wasm_import_conflict/platform/targets/wasm32/host.wasm"},
        }));

        // A wasm host whose export reaches one of its platform's two provides,
        // and which defines nothing else.
        prepared_hosts_step.dependOn(buildAndCopyWasmHostObject(b, wasm_target, optimize, strip, omit_frame_pointer, .{
            .name = "unreached_provide_host",
            .root_source_file = "test/wasm/issue_13195_unreached_provide/wasm_host.zig",
            .imports = &.{},
            .bundle_compiler_rt = false,
            .dest_paths = &.{"test/wasm/issue_13195_unreached_provide/platform/targets/wasm32/host.wasm"},
        }));
    }

    for (glibc_cross_targets) |cross_target| {
        if (host_only and (cross_target.query.os_tag != target.result.os.tag or cross_target.query.cpu_arch != target.result.cpu.arch)) {
            continue;
        }
        if (generateGlibcStub(b, cross_target)) |stubs| {
            prepared_hosts_step.dependOn(&stubs.step);
        }
    }

    b.getInstallStep().dependOn(prepared_hosts_step);

    return .{ .wasm32 = wasm_host_step, .wasm32v1 = wasm_v1_host_step, .native = native_hosts };
}

/// Makes `roc_cache_dir` the whole environment of a cached `roc build` step.
///
/// `Step.Run.setEnvironmentVariable` on its own starts from a copy of this
/// process's environment, and Zig hashes every variable of that copy into the
/// step's cache key. The step then reran whenever any variable differed, as
/// one always does between the CI job that builds and the shards that restore
/// its cache; its output moved, and each test binary embedding that path was
/// recompiled.
///
/// A cache root is all `roc build` needs from the environment for an app whose
/// platform is a local path. `ROC_CACHE_DIR` names it, and it holds the module
/// cache and the scratch directory for objects (`getDefaultCacheDir` in
/// src/compile/cache_config.zig). The package download directory is looked up
/// as well, from `XDG_CACHE_HOME`, `LOCALAPPDATA` and `HOME`, but only URL
/// packages use it (`ensurePackageCacheDir` in src/compile/compile_build.zig).
/// Linking runs in-process and names every input, and the Windows SDK lookup
/// passes its own empty environment (src/cli/linker.zig).
fn setRocBuildEnvironment(run: *Step.Run, roc_cache_dir: []const u8) void {
    run.clearEnvironment();
    run.setEnvironmentVariable("ROC_CACHE_DIR", roc_cache_dir);
}

/// A `roc build` run and the artifact it produces.
const RocAppBuild = struct {
    run: *Step.Run,
    output: std.Build.LazyPath,
};

/// `roc build --opt=speed` of one prebuilt platform-test app for `target_dir`,
/// with its own isolated roc cache under `cache_dir`, after the platform host
/// in `host_step` is prepared. The app and its platform read nothing outside
/// the app's directory, so the build gets a prepared tree of only that
/// directory.
fn addPrebuiltRocApp(
    b: *std.Build,
    roc_exe: *Step.Compile,
    build_roc_step: *Step,
    host_step: *Step,
    target_dir: []const u8,
    cache_dir: []const u8,
    app_path: []const u8,
    exe_name: []const u8,
) RocAppBuild {
    const run = b.addRunArtifact(roc_exe);
    run.addArgs(&.{ "build", "--opt=speed", b.fmt("--target={s}", .{target_dir}) });
    setRocBuildEnvironment(run, cache_dir);
    const output = run.addPrefixedOutputFileArg("--output=", exe_name);
    run.addFileArg(test_fixtures.cachedDirectory(std.fs.path.dirname(app_path).?, &.{host_step}).path(b, app_path));
    run.step.dependOn(host_step);
    run.step.dependOn(build_roc_step);
    return .{ .run = run, .output = output };
}

/// `roc build --target=wasm32` of one app staged in `sources`, which holds the
/// app, its platform's Roc modules, and the wasm host. Every file the build
/// reads lives under that staged directory, whose path is derived from all of
/// their contents, so the step is cached exactly when its inputs are unchanged.
///
/// The run follows `build_roc_step`, which installs `roc`: a run hashes an
/// artifact by its installed path once installed and by its cache path before,
/// so ordering it after the install keeps its cache key from depending on
/// which of the two the scheduler happened to reach first.
fn addWasmStaticLibAppBuild(
    b: *std.Build,
    roc_exe: *Step.Compile,
    build_roc_step: *Step,
    build_test_hosts_step: *Step,
    sources: *Step.WriteFile,
    app: []const u8,
    options: []const []const u8,
    output_basename: []const u8,
    target_name: []const u8,
) RocAppBuild {
    const run = b.addRunArtifact(roc_exe);
    run.step.dependOn(build_roc_step);
    // Fixture compilation needs the complete prepared host libraries.
    run.step.dependOn(build_test_hosts_step);
    run.addArg("build");
    run.addFileArg(sources.getDirectory().path(b, app));
    run.addArgs(options);
    run.addArg(b.fmt("--target={s}", .{target_name}));
    const wasm = run.addPrefixedOutputFileArg("--output=", output_basename);
    return .{ .run = run, .output = wasm };
}

/// One `roc build` cart staged from `test/wasm`, and the wasm static-lib
/// runner arguments that check it.
const WasmStaticLibCart = struct {
    app: []const u8,
    options: []const []const u8,
    output: []const u8,
    target: []const u8 = "wasm32",
    /// Runner arguments, or null for a cart that is only built.
    run_args: ?[]const []const u8,
    /// `ROC_WASM_SPLIT_BYTES` for the build: every procedure with more code
    /// than this is emitted as a family of functions of at most this many
    /// bytes each (design.md, "Wasm Function Limits"). The compiler reads it
    /// in Debug builds, which CI's is.
    split_bytes: ?[]const u8 = null,
};

const wasm_static_lib_carts = [_]WasmStaticLibCart{
    .{ .app = "list_builtin_static_lib_app.roc", .options = &.{}, .output = "list_builtin_static_lib_app.wasm", .run_args = &.{ "--expected", "ok" } },
    .{ .app = "builtin_routing_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "builtin_routing_static_lib_app.wasm.a", .run_args = null },
    .{ .app = "builtin_routing_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "builtin_routing_static_lib_app_v1.wasm", .target = "wasm32v1", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" } },
    // The optimizing backend inlines every builtin this cart routes to, and the
    // wasm backend must select all of them in position-independent code.
    .{ .app = "builtin_routing_static_lib_app.roc", .options = &.{"--opt=size"}, .output = "builtin_routing_size_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" } },
    .{ .app = "builtin_routing_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "builtin_routing_speed_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" } },
    .{ .app = "single_variant_hosted_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "single_variant_hosted_static_lib_app.wasm", .run_args = &.{ "--expected", "ok" } },
    // Host ABI gate on wasm32: a hosted Try unwrapped with `?` into a wider
    // error row must still reach the host through its declared boundary,
    // which the cart shows by returning the host's own "ok".
    .{ .app = "hosted_try_widen_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "hosted_try_widen_static_lib_app.wasm", .run_args = &.{ "--expected", "ok" } },
    .{ .app = "str_concat_join_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "str_concat_join_static_lib_app.wasm", .run_args = &.{ "--expected", "X:1Y:2", "--max-allocs", "0" } },
    .{ .app = "issue_10957_json_camel_long_field_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_10957_json_camel_long_field_static_lib_app.wasm", .run_args = &.{ "--expected", "14" } },
    // A derived parser built for wasm32 runs on `Ok` and `Err` inputs alike,
    // with both strategies, and an `Err` crosses its use's widened row.
    .{ .app = "issue_12787_derived_parser_static_lib_app.roc", .options = &.{ "--opt=size", "--specialize=no" }, .output = "issue_12787_derived_parser_boxy_static_lib_app.wasm", .run_args = &.{ "--expected", "ok 14 A 5|ok 14 B text|Missing field: tag|Invalid JSON|rejected before parsing: long enough for the heap" } },
    .{ .app = "issue_12787_derived_parser_static_lib_app.roc", .options = &.{ "--opt=size", "--specialize=yes" }, .output = "issue_12787_derived_parser_specialized_static_lib_app.wasm", .run_args = &.{ "--expected", "ok 14 A 5|ok 14 B text|Missing field: tag|Invalid JSON|rejected before parsing: long enough for the heap" } },
    .{ .app = "str_interp_leading_literal_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "str_interp_leading_literal_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--min-allocs", "1", "--max-allocs", "2" } },
    .{ .app = "str_concat_unique_reuse_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "str_concat_unique_reuse_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--min-allocs", "1", "--max-allocs", "1" } },
    // End-to-end cart gate for `for` loops over iterator adapter chains. The
    // size build covers the LLVM cart path, and the dev build covers wasm
    // composite loop-state rebinding for iterators that wrap iterators.
    // "ok" means every inlined `for` over append/map/concat/chained adapter
    // chains ran to completion with correct sums (i.e. the loop advanced its
    // inner iterators and terminated). `--assert-alloc-balanced` also catches
    // a per-step allocate/free leak in the loop. The absolute-size ceiling
    // catches a gross size blowup of the iterator cart; the premium over the
    // noiter twin is read from the two printed sizes, not a hard gate.
    .{ .app = "iter_for_static_lib_app.roc", .options = &.{"--opt=size"}, .output = "iter_for_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--max-bytes", "65536" } },
    .{ .app = "iter_for_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "iter_for_static_lib_app_dev.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" } },
    // Dev-mode recursive iterator construction: a chain whose length is
    // decided at run time forms a self-containing lambda set, which boxes.
    .{ .app = "iter_recursive_concat_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "iter_recursive_concat_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--max-bytes", "750000" } },
    // Static-data hoisting gate: a constant list literal consumed via
    // `.iter()` must materialize as static data and allocate nothing, so the
    // whole chain (base list included) is zero-alloc on the cart path.
    // `--max-allocs 0` is a strictly stronger assertion than
    // `--assert-alloc-balanced`. `--specialize=yes` selects the specialized
    // lowering, whose iterators are by-value records.
    .{ .app = "iter_list_hoist_static_lib_app.roc", .options = &.{ "--opt=size", "--specialize=yes" }, .output = "iter_list_hoist_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--max-allocs", "0" } },
    // Noiter twin: the same sums over plain list literals. The runner prints
    // each cart's byte size, so the iter build minus this baseline is the
    // iterator-adapter premium tracked in CI.
    .{ .app = "iter_for_noiter_static_lib_app.roc", .options = &.{"--opt=size"}, .output = "iter_for_noiter_static_lib_app.wasm", .run_args = &.{ "--expected", "ok" } },
    .{ .app = "rc_cleanup_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "rc_cleanup_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--min-allocs", "1" } },
    .{ .app = "rc_cleanup_model_list_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "rc_cleanup_model_list_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--min-allocs", "2" } },
    .{ .app = "box_zst_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "box_zst_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" } },
    .{ .app = "boxed_model_update_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "boxed_model_update_static_lib_app.wasm", .run_args = &.{ "--expected", "ok" } },
    .{ .app = "issue_10836_boxed_low_alignment_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_10836_boxed_low_alignment_static_lib_app.wasm", .run_args = &.{ "--expected", "7,9;11,13;Inc(42)" } },
    .{ .app = "issue_12560_boxed_bool_not_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_12560_boxed_bool_not_static_lib_app.wasm", .run_args = &.{ "--expected", "ok" } },
    // Dropping a value of a recursive type nests no wasm frame per level of
    // the value, under either backend.
    .{ .app = "issue_12917_deep_recursive_drop_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_12917_deep_recursive_drop_dev_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" } },
    .{ .app = "issue_12917_deep_recursive_drop_static_lib_app.roc", .options = &.{"--opt=size"}, .output = "issue_12917_deep_recursive_drop_size_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" } },
    // A constant record whose pointer fields are laid out in the opposite
    // order to their field order: its relocations must still reach the
    // object in offset order, or wasm-ld refuses it (#11419).
    .{ .app = "issue_11419_static_record_reloc_order_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_11419_static_record_reloc_order_static_lib_app.wasm", .run_args = &.{ "--expected", "id=txt" } },
    // Two `List.concat` calls over different refcounted element types keep
    // the element incref/decref callbacks indirect, so the generated RC
    // helpers must carry the callback ABI's signature exactly or wasm traps
    // at the `call_indirect` (#11454). Only the optimizing backend reaches
    // the indirect call, so this cart is built at `--opt=speed`.
    .{ .app = "issue_11454_concat_rc_callback_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "issue_11454_concat_rc_callback_static_lib_app.wasm", .run_args = &.{ "--expected", "{\"favoritesCount\":14} a, {\"favoritesCount\":14} b, {\"favoritesCount\":14} c, {\"favoritesCount\":14} d" } },
    // A boxed erased callable whose capture is refcounted: the helper in its
    // `Payload.on_drop` slot must carry the published host on-drop
    // signature, which wasm checks at the runtime's `call_indirect`.
    .{ .app = "erased_callable_on_drop_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "erased_callable_on_drop_static_lib_app.wasm", .run_args = &.{ "--expected", "{\"favoritesCount\":14} ok" } },
    // The same cart on the wasm backend, whose generated on-drop adapter is
    // a separate code path from the optimizing backend's.
    .{ .app = "erased_callable_on_drop_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "erased_callable_on_drop_dev_static_lib_app.wasm", .run_args = &.{ "--expected", "{\"favoritesCount\":14} ok" } },
    // A nominal tag union carrying `Box({})`, a box of a zero-sized
    // payload, as the payload of a multi-variant tag union matched at a
    // runtime value. The dev wasm backend must emit a module that
    // validates and runs (#11455).
    .{ .app = "issue_11455_boxed_zst_nominal_payload_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_11455_boxed_zst_nominal_payload_static_lib_app.wasm", .run_args = &.{ "--expected", "{\"favoritesCount\":14}" } },
    // Unbounded recursion under a 16 KiB stack must trap out of bounds and
    // leave static data untouched. The stack occupies the lowest addresses
    // and grows down toward 0, so nothing can sit below it to be overwritten.
    // Both backends allocate their own shadow-stack frames.
    .{ .app = "stack_overflow_traps_static_lib_app.roc", .options = &.{ "--opt=speed", "--wasm-stack-size=16384" }, .output = "stack_overflow_traps_static_lib_app.wasm", .run_args = &.{"--expect-stack-overflow-trap"} },
    .{ .app = "stack_overflow_traps_static_lib_app.roc", .options = &.{ "--opt=dev", "--wasm-stack-size=16384" }, .output = "stack_overflow_traps_dev_static_lib_app.wasm", .run_args = &.{"--expect-stack-overflow-trap"} },
    // The same recursion on a platform that reserves the addresses below its
    // global_base: the stack sits above static data, so generated code checks
    // its bounds and traps at the check instead (#12554).
    .{ .app = "stack_overflow_reserved_low_memory_static_lib_app.roc", .options = &.{ "--opt=speed", "--wasm-stack-size=16384" }, .output = "stack_overflow_reserved_low_memory_static_lib_app.wasm", .run_args = &.{"--expect-stack-overflow-trap"} },
    .{ .app = "stack_overflow_reserved_low_memory_static_lib_app.roc", .options = &.{ "--opt=dev", "--wasm-stack-size=16384" }, .output = "stack_overflow_reserved_low_memory_dev_static_lib_app.wasm", .run_args = &.{"--expect-stack-overflow-trap"} },
    .{ .app = "stack_overflow_reserved_low_memory_static_lib_app.roc", .options = &.{ "--opt=dev", "--specialize=no", "--wasm-stack-size=16384" }, .output = "stack_overflow_reserved_low_memory_boxy_static_lib_app.wasm", .run_args = &.{"--expect-stack-overflow-trap"} },
    // Programs on that platform run as they do on any other.
    .{ .app = "reserved_low_memory_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "reserved_low_memory_dev_static_lib_app.wasm", .run_args = &.{ "--expected", "20203" } },
    .{ .app = "reserved_low_memory_static_lib_app.roc", .options = &.{"--opt=size"}, .output = "reserved_low_memory_size_static_lib_app.wasm", .run_args = &.{ "--expected", "20203" } },
    .{ .app = "reserved_low_memory_static_lib_app.roc", .options = &.{ "--opt=dev", "--specialize=no" }, .output = "reserved_low_memory_boxy_static_lib_app.wasm", .run_args = &.{ "--expected", "20203" } },
    .{ .app = "reserved_low_memory_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "reserved_low_memory_v1_static_lib_app.wasm", .target = "wasm32v1", .run_args = &.{ "--expected", "20203" } },
    .{ .app = "issue_11529_top_level_boxed_function_static_lib_app.roc", .options = &.{ "--opt=dev", "--no-cache" }, .output = "issue_11529_top_level_boxed_function_static_lib_app.wasm", .run_args = &.{ "--expected", "x" } },
    // A 64 KiB record through ten match arms stays within the engine's
    // function limits under every strategy and level, with bulk copies and
    // with WebAssembly 1.0's copy loops (#12785). The runner checks every
    // function of every cart against the limits.
    .{ .app = "issue_12785_big_record_match_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_12785_big_record_match_static_lib_app.wasm", .run_args = &.{ "--expected", "1.0 4.0 9.0 21" } },
    .{ .app = "issue_12785_big_record_match_static_lib_app.roc", .options = &.{ "--opt=dev", "--specialize=no" }, .output = "issue_12785_big_record_match_boxy_static_lib_app.wasm", .run_args = &.{ "--expected", "1.0 4.0 9.0 21" } },
    .{ .app = "issue_12785_big_record_match_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_12785_big_record_match_v1_static_lib_app.wasm", .target = "wasm32v1", .run_args = &.{ "--expected", "1.0 4.0 9.0 21" } },
    // A large copy does not recurse, with bulk copies and with WebAssembly
    // 1.0's `memcpy`.
    .{ .app = "large_copy_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "large_copy_static_lib_app.wasm", .run_args = &.{ "--expected", "8388608" } },
    .{ .app = "large_copy_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "large_copy_v1_static_lib_app.wasm", .target = "wasm32v1", .run_args = &.{ "--expected", "8388608" } },
    // UTF-8 and UTF-16 decoding report the same errors and lossy output with
    // the wasm32 builtins' simd128 kernels as with wasm32v1's scalar ones.
    .{ .app = "utf_errors_at_every_position_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "utf_errors_at_every_position_static_lib_app.wasm", .run_args = &.{ "--expected", "ok" } },
    .{ .app = "utf_errors_at_every_position_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "utf_errors_at_every_position_v1_static_lib_app.wasm", .target = "wasm32v1", .run_args = &.{ "--expected", "ok" } },
    .{ .app = "utf_errors_at_every_position_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "utf_errors_at_every_position_speed_static_lib_app.wasm", .run_args = &.{ "--expected", "ok" } },
    .{ .app = "utf_errors_at_every_position_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "utf_errors_at_every_position_speed_v1_static_lib_app.wasm", .target = "wasm32v1", .run_args = &.{ "--expected", "ok" } },
    .{ .app = "issue_12785_big_record_match_static_lib_app.roc", .options = &.{"--opt=size"}, .output = "issue_12785_big_record_match_size_static_lib_app.wasm", .run_args = &.{ "--expected", "1.0 4.0 9.0 21" } },
    // The same programs with every procedure split into fragments of a few
    // bytes: a split procedure computes what its direct emission computes.
    .{ .app = "issue_12785_big_record_match_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_12785_big_record_match_split_static_lib_app.wasm", .run_args = &.{ "--expected", "1.0 4.0 9.0 21" }, .split_bytes = "64" },
    .{ .app = "issue_12785_big_record_match_static_lib_app.roc", .options = &.{ "--opt=dev", "--specialize=no" }, .output = "issue_12785_big_record_match_boxy_split_static_lib_app.wasm", .run_args = &.{ "--expected", "1.0 4.0 9.0 21" }, .split_bytes = "64" },
    .{ .app = "issue_12785_big_record_match_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_12785_big_record_match_v1_split_static_lib_app.wasm", .target = "wasm32v1", .run_args = &.{ "--expected", "1.0 4.0 9.0 21" }, .split_bytes = "64" },
    .{ .app = "builtin_routing_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "builtin_routing_split_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" }, .split_bytes = "64" },
    .{ .app = "rc_cleanup_model_list_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "rc_cleanup_model_list_split_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--min-allocs", "2" }, .split_bytes = "64" },
    .{ .app = "iter_recursive_concat_static_lib_app.roc", .options = &.{ "--opt=dev", "--specialize=no" }, .output = "iter_recursive_concat_boxy_split_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" }, .split_bytes = "64" },
    // A wide record read field by field in deep recursion fits the default
    // shadow stack: a record `ref.local` shares bytes rather than copying
    // them (#12778).
    .{ .app = "issue_12778_wide_record_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_12778_wide_record_static_lib_app.wasm", .run_args = &.{ "--expected", "51181" } },
    .{ .app = "issue_12778_wide_record_static_lib_app.roc", .options = &.{ "--opt=dev", "--specialize=no" }, .output = "issue_12778_wide_record_boxy_static_lib_app.wasm", .run_args = &.{ "--expected", "51181" } },
    .{ .app = "issue_12778_wide_record_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_12778_wide_record_v1_static_lib_app.wasm", .target = "wasm32v1", .run_args = &.{ "--expected", "51181" } },
    .{ .app = "issue_12778_wide_record_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_12778_wide_record_split_static_lib_app.wasm", .run_args = &.{ "--expected", "51181" }, .split_bytes = "256" },
    // A recursion through a closure call whose lambda set has 256 members
    // fits a 1 MiB shadow stack: the calling function's frame does not grow
    // with the member count (#12922).
    .{ .app = "issue_12922_lambda_set_frame_static_lib_app.roc", .options = &.{ "--opt=dev", "--wasm-stack-size=1048576" }, .output = "issue_12922_lambda_set_frame_static_lib_app.wasm", .run_args = &.{ "--expected", "20" } },
    // The same storage contract holds for Boxy's runtime producers and for
    // WebAssembly 1.0, not only the specialized bulk-memory path.
    .{ .app = "issue_12922_lambda_set_frame_static_lib_app.roc", .options = &.{ "--opt=dev", "--specialize=no", "--wasm-stack-size=1048576" }, .output = "issue_12922_lambda_set_frame_boxy_static_lib_app.wasm", .run_args = &.{ "--expected", "20" } },
    .{ .app = "issue_12922_lambda_set_frame_static_lib_app.roc", .options = &.{ "--opt=dev", "--wasm-stack-size=1048576" }, .output = "issue_12922_lambda_set_frame_v1_static_lib_app.wasm", .target = "wasm32v1", .run_args = &.{ "--expected", "20" } },
    .{ .app = "issue_12922_lambda_set_frame_static_lib_app.roc", .options = &.{ "--opt=dev", "--specialize=no", "--wasm-stack-size=1048576" }, .output = "issue_12922_lambda_set_frame_boxy_v1_static_lib_app.wasm", .target = "wasm32v1", .run_args = &.{ "--expected", "20" } },
    // Narrowing try conversions from 128-bit integers (#12782).
    .{ .app = "issue_12782_i128_narrow_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_12782_i128_narrow_static_lib_app.wasm", .run_args = &.{ "--expected", "u8=Ok(3) u16=Ok(3) i8=Ok(3) i16=Ok(3) u32=Ok(3) i64=Ok(3) neg_u8=Err(OutOfRange) neg_i8=Ok(-3) big_u8=Err(OutOfRange) big_u16=Ok(300) un_u8=Ok(3) un_i16=Ok(3)" } },
    .{ .app = "issue_12782_i128_narrow_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_12782_i128_narrow_v1_static_lib_app.wasm", .target = "wasm32v1", .run_args = &.{ "--expected", "u8=Ok(3) u16=Ok(3) i8=Ok(3) i16=Ok(3) u32=Ok(3) i64=Ok(3) neg_u8=Err(OutOfRange) neg_i8=Ok(-3) big_u8=Err(OutOfRange) big_u16=Ok(300) un_u8=Ok(3) un_i16=Ok(3)" } },
    .{ .app = "issue_12782_i128_narrow_static_lib_app.roc", .options = &.{"--opt=size"}, .output = "issue_12782_i128_narrow_size_static_lib_app.wasm", .run_args = &.{ "--expected", "u8=Ok(3) u16=Ok(3) i8=Ok(3) i16=Ok(3) u32=Ok(3) i64=Ok(3) neg_u8=Err(OutOfRange) neg_i8=Ok(-3) big_u8=Err(OutOfRange) big_u16=Ok(300) un_u8=Ok(3) un_i16=Ok(3)" } },
    // A string pattern that misses on its second delimiter leaves the value
    // the next branch binds intact (#13426).
    .{ .app = "issue_13426_str_match_miss_capture_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_13426_str_match_miss_capture_static_lib_app.wasm", .run_args = &.{ "--expected", "1 2" } },
    .{ .app = "issue_13426_str_match_miss_capture_static_lib_app.roc", .options = &.{ "--opt=dev", "--specialize=no" }, .output = "issue_13426_str_match_miss_capture_boxy_static_lib_app.wasm", .run_args = &.{ "--expected", "1 2" } },
    .{ .app = "issue_13426_str_match_miss_capture_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "issue_13426_str_match_miss_capture_speed_static_lib_app.wasm", .run_args = &.{ "--expected", "1 2" } },
    // 128-bit division by constants and Dec multiplication by literals give the general results.
    .{ .app = "issue_13120_constant_division_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_13120_constant_division_static_lib_app.wasm", .run_args = &.{ "--expected", "8560023612464098840356332485011982093 -47563564989796574423723 -2467113629631771880881254 306601077135995524505870214127947545914 100545767844800574170399395428677235505 -46929946535769473459149627193122369783" } },
    .{ .app = "issue_13120_constant_division_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_13120_constant_division_v1_static_lib_app.wasm", .target = "wasm32v1", .run_args = &.{ "--expected", "8560023612464098840356332485011982093 -47563564989796574423723 -2467113629631771880881254 306601077135995524505870214127947545914 100545767844800574170399395428677235505 -46929946535769473459149627193122369783" } },
    .{ .app = "issue_13120_constant_division_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "issue_13120_constant_division_speed_static_lib_app.wasm", .run_args = &.{ "--expected", "8560023612464098840356332485011982093 -47563564989796574423723 -2467113629631771880881254 306601077135995524505870214127947545914 100545767844800574170399395428677235505 -46929946535769473459149627193122369783" } },
    .{ .app = "issue_13120_dec_literal_bounds_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_13120_dec_literal_bounds_static_lib_app.wasm", .run_args = &.{ "--expected", "3402823669209384634633746074317682114 -3402823669209384634633746074317682114 3402823669209384634633746074317682115 -3402823669209384634633746074317682115 -34028236692093846346337460743176821145 34028236692093846346337460743176821145 -34028236692093846346337460743176821147 34028236692093846346337460743176821147 170141183460469231731687303715884 -170141183460469231731687303715884 0 0 1 170141183460469231731687303715884105726 -170141183460469231731687303715884105726 340282366920938463463374607431722661 -340282366920938463463374607431722661 340282366920938463463374607431846118 -340282366920938463463374607431846118" } },
    .{ .app = "issue_13120_dec_literal_bounds_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "issue_13120_dec_literal_bounds_speed_static_lib_app.wasm", .run_args = &.{ "--expected", "3402823669209384634633746074317682114 -3402823669209384634633746074317682114 3402823669209384634633746074317682115 -3402823669209384634633746074317682115 -34028236692093846346337460743176821145 34028236692093846346337460743176821145 -34028236692093846346337460743176821147 34028236692093846346337460743176821147 170141183460469231731687303715884 -170141183460469231731687303715884 0 0 1 170141183460469231731687303715884105726 -170141183460469231731687303715884105726 340282366920938463463374607431722661 -340282366920938463463374607431722661 340282366920938463463374607431846118 -340282366920938463463374607431846118" } },
    .{ .app = "issue_13017_empty_utf8_concat_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "issue_13017_empty_utf8_concat_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" } },
    .{ .app = "str_to_utf8_shapes_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "str_to_utf8_shapes_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" } },
    .{ .app = "str_to_utf8_shapes_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "str_to_utf8_shapes_speed_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" } },
    // The issue 13020 and list rest pattern dev carts count the dev Wasm
    // backend's sublist ownership outcomes in the specialized lowering, which
    // `--opt=dev` selects only when asked.
    .{ .app = "issue_13020_drop_last_releases_items_static_lib_app.roc", .options = &.{ "--opt=dev", "--specialize=yes" }, .output = "issue_13020_drop_last_releases_items_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--max-allocs", "2" } },
    .{ .app = "issue_13020_drop_last_releases_items_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "issue_13020_drop_last_releases_items_speed_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--max-allocs", "2" } },
    .{ .app = "issue_13020_empty_view_releases_source_static_lib_app.roc", .options = &.{ "--opt=dev", "--specialize=yes" }, .output = "issue_13020_empty_view_releases_source_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--max-allocs", "2" } },
    .{ .app = "issue_13020_empty_view_releases_source_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "issue_13020_empty_view_releases_source_speed_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--max-allocs", "2" } },
    .{ .app = "drop_last_in_place_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "drop_last_in_place_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--max-allocs", "2" } },
    .{ .app = "drop_last_in_place_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "drop_last_in_place_speed_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--max-allocs", "2" } },
    // Removing and reinserting a key in a dictionary held by one box reuses
    // its lists. Each round allocates only `edit`'s boxes (two per round in
    // dev and size, which keep `edit` a call); copying the entries on every
    // reinsert would add at least one allocation per round.
    .{ .app = "dict_remove_reinsert_box_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "dict_remove_reinsert_box_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--max-allocs", "480" } },
    .{ .app = "dict_remove_reinsert_box_static_lib_app.roc", .options = &.{"--opt=size"}, .output = "dict_remove_reinsert_box_size_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--max-allocs", "480" } },
    .{ .app = "dict_remove_reinsert_box_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "dict_remove_reinsert_box_speed_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--max-allocs", "260" } },
    .{ .app = "list_rest_patterns_static_lib_app.roc", .options = &.{ "--opt=dev", "--specialize=yes" }, .output = "list_rest_patterns_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--max-allocs", "4" } },
    .{ .app = "list_rest_patterns_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "list_rest_patterns_speed_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced", "--max-allocs", "4" } },
    .{ .app = "release_excess_capacity_static_lib_app.roc", .options = &.{"--opt=dev"}, .output = "release_excess_capacity_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" } },
    .{ .app = "release_excess_capacity_static_lib_app.roc", .options = &.{"--opt=speed"}, .output = "release_excess_capacity_speed_static_lib_app.wasm", .run_args = &.{ "--expected", "ok", "--assert-alloc-balanced" } },
};

pub fn build(b: *std.Build) void {
    test_fixtures = .{ .b = b };

    // Build/run split used by MiniCI:
    // - `build-*` steps own compile, install, generation, and prep work.
    // - `run-*` steps own execution of checks/tests/tools after prep is done.
    // - If a `run-*` step needs a binary or generated input, wire that work into
    //   a `build-*` step and add it to `build-ci`.
    // - The user-facing step for building the Roc CLI is `roc`.
    // - Do not add duplicate alias steps. References should use the exact
    //   `roc`, `build-*`, `run-*`, `run-check-*`, or `run-test-*` step name.
    // - MiniCI runs `build-ci` once and then runs leaf `run-*` jobs. Keep
    //   aggregate steps out of MiniCI so each job remains independently
    //   reportable and re-runnable.
    // MiniCI checks this split: after `build-ci`, a run job that runs a compile
    // step fails the cache-reuse canary unless the job lists that step in its
    // `expected_compiles` (see `jobs` in src/build/minici.zig).
    const build_ci_step = b.step("build-ci", "Build all binaries used by MiniCI");
    const build_roc_step = b.step("roc", "Build the roc compiler without running it");
    const build_roc_debug_step = b.step("roc-debug", "Build a host-only roc compiler without cross-compilation targets for fast local edit/rebuild loops");
    const run_roc_step = b.step("run-roc", "Build and run the roc cli");
    const build_check_tools_step = b.step("build-check-tools", "Build host check tools used by CI");
    const run_check_zig_format_step = b.step("run-check-zig-format", "Check formatting of all zig code");
    const run_check_zig_lints_step = b.step("run-check-zig-lints", "Run Zig lints");
    const run_check_source_bidi_step = b.step("run-check-source-bidi", "Reject bidirectional controls in tracked source and paths");
    const run_check_supported_systems_step = b.step("run-check-supported-systems", "Check that docs/supported-systems.md states the requirements the compiler is built with");
    const run_check_tidy_step = b.step("run-check-tidy", "Run code tidiness checks");
    const run_check_git_lints_step = b.step("run-check-git-lints", "Run Git-backed code checks");
    const run_check_test_asset_coverage_step = b.step("run-check-test-asset-coverage", "Check that every app .roc file in spec-driven test asset dirs has a spec entry");
    const run_check_type_checker_patterns_step = b.step("run-check-type-checker-patterns", "Check forbidden type-checker patterns");
    const run_check_enum_from_int_zero_step = b.step("run-check-enum-from-int-zero", "Check forbidden @enumFromInt(0) usage");
    const run_check_unused_suppression_step = b.step("run-check-unused-suppression", "Check unused-variable suppression patterns");
    const run_check_semantic_audit_step = b.step("run-check-semantic-audit", "Run the checked-data audit gate");
    const run_check_postcheck_architecture_step = b.step("run-check-postcheck-architecture", "Check that deleted post-check output/remapping APIs stay gone");
    const run_check_panic_step = b.step("run-check-panic", "Check forbidden panic usage in interpreter and builtins");
    const run_check_unreachable_rationale_step = b.step("run-check-unreachable-rationale", "Check that every unreachable states its invariant");
    const run_check_cli_global_stdio_step = b.step("run-check-cli-global-stdio", "Check forbidden global stdio usage in CLI code");
    const run_check_test_wiring_step = b.step("run-check-test-wiring", "Check test files are wired");
    const run_check_builtin_format_step = b.step("run-check-builtin-format", "Check Builtin.roc formatting");
    const build_check_glue_abi_step = b.step("build-check-glue-abi", "Build the generated Zig glue ABI lock objects and the foreign ABI lock generator");
    const run_check_glue_abi_step = b.step("run-check-glue-abi", "Check generated Zig glue against the canonical host ABI");
    const run_check_simd_codegen_step = b.step("run-check-simd-codegen", "Check that optimized integer SIMD kernels select native instructions");
    const run_check_match_extension_codegen_step = b.step("run-check-match-extension-codegen", "Check the pinned instruction counts for the match-extension loop");
    const run_check_baseline_codegen_step = b.step("run-check-baseline-codegen", "Check that v1 targets emit no instruction above the architecture baseline");
    const run_check_arm32_encoding_oracle_step = b.step("run-check-arm32-encoding-oracle", "Check that the arm32 encoder tests match the assembler oracle");
    const run_arm32_encoding_oracle_step = b.step("run-arm32-encoding-oracle", "Regenerate the arm32 encoder tests from the assembler oracle");
    const run_check_arm32_link_smoke_step = b.step("run-check-arm32-link-smoke", "Check that an arm32 object links and its relocations resolve to their targets");
    const run_check_zig_libc_runtime_step = b.step("run-check-zig-libc-runtime-relative-cache", "Check that the C runtime copy tool works with a relative Zig global cache");
    const run_check_arm32_linked_step = b.step("run-check-arm32-linked", "Run small Roc programs the arm32 dev backend compiles, and roc's arm32 entry, under qemu-arm-static");
    const run_check_arm32_linked_kept_step = b.step("run-check-arm32-linked-kept", "Run the executables build-arm32-linked keeps, with their run.sh, under qemu-arm-static on the CPU floor");
    const build_arm32_linked_step = b.step("build-arm32-linked", "Build the arm32 linked tests' executables, their expected output and a script that runs them, into zig-out/arm32-linked, without running them");
    const run_test_arm32_unit_step = b.step(arm32_unit.small_step, "Run the Zig unit tests built for arm32 Linux, except the large suites, under qemu-arm-static on the arm32 CPU floor");
    const run_check_arm32_cpu_floor_step = b.step("run-check-arm32-cpu-floor", "Run roc's arm32 entry, in a small program, under qemu-arm-static on the CPU floor and on CPUs below it");
    const run_check_arm32_programs_step = b.step("run-check-arm32-programs", "Build Roc programs for arm32musl with the dev backend and check what they print under qemu-arm-static");
    const run_check_str_eq_same_allocation_step = b.step("run-check-str-eq-same-allocation", "Check that comparing a string against itself does not read its bytes");
    const run_check_dev_range_loop_cost_step = b.step("run-check-dev-range-loop-cost", "Check that a for loop over a range stays within its per-iteration instruction budget in dev builds");
    const run_check_record_consumer_copies_step = b.step("run-check-record-consumer-copies", "Check that a record costs the same copies whether its consumer is applied to it or passed down to it");
    const build_snapshot_tool_step = b.step("build-snapshot-tool", "Build the snapshot tool");
    const build_valgrind_step = b.step("build-valgrind", "Build roc and the snapshot tool, and copy the native str and int test hosts into the checkout, for the CI Valgrind job");
    const run_check_snapshots_step = b.step("run-check-snapshots", "Regenerate snapshots and fail if tracked snapshots changed");
    const build_test_zig_step = b.step("build-test-zig", "Build Zig unit-test binaries");
    const run_test_zig_step = b.step("run-test-zig", "Run Zig unit tests");
    const build_test_lsp_integration_runner_step = b.step("build-test-lsp-integration-runner", "Build LSP integration test harness");
    const build_test_eval_runner_step = b.step("build-test-eval-runner", "Build eval test runner");
    const run_test_eval_step = b.step("run-test-eval", "Run eval tests in parallel across enabled backends");
    const run_test_eval_arm32_step = b.step("run-test-eval-arm32", "Run the eval corpus with the runner built for arm32 Linux, under qemu-arm-static on the arm32 CPU floor");
    const run_test_eval_llvm_float_bits_step = b.step("run-test-eval-llvm-float-bits", "Check that float results agree bit for bit across backends, LLVM included");
    const run_test_simd_differential_step = b.step("run-test-simd-differential", "Run the exhaustive integer-SIMD oracle corpus through every compiler consumer");
    const build_test_eval_host_effects_runner_step = b.step("build-test-eval-host-effects-runner", "Build runtime host-effects eval test runner");
    const run_test_eval_host_effects_step = b.step("run-test-eval-host-effects", "Run runtime host-effects eval tests across supported backends");
    const build_test_strategy_differential_runner_step = b.step("build-test-strategy-differential-runner", "Build the cross-strategy differential harness");
    const run_test_strategy_differential_step = b.step("run-test-strategy-differential", "Run every eval and host-effects program under both lowering strategies and require agreement");
    const build_playground_step = b.step("build-playground", "Build the WASM playground");
    const build_playground_wasm_archive_step = b.step("build-playground-wasm-archive", "Build playground.wasm and zstd-compress it under zig-out/lib/playground");
    const build_repl_wasm_step = b.step("build-repl-wasm", "Build the dedicated REPL WebAssembly module");
    const build_repl_wasm_archive_step = b.step("build-repl-wasm-archive", "Build repl.wasm and zstd-compress it under zig-out/lib/repl");
    const build_test_repl_wasm_runner_step = b.step("build-test-repl-wasm-runner", "Build the dedicated REPL WebAssembly protocol test runner");
    const run_test_repl_wasm_step = b.step("run-test-repl-wasm", "Run the dedicated REPL WebAssembly protocol tests");
    const build_web_step = b.step("build-web", "Build the playground, REPL, and echo web artifacts");
    const build_test_playground_runner_step = b.step("build-test-playground-runner", "Build the integration test suite for the WASM playground");
    const run_test_playground_step = b.step("run-test-playground", "Run the integration test suite for the WASM playground");
    const build_test_cli_runners_step = b.step("build-test-cli-runners", "Build CLI integration test runners");
    const run_test_cli_step = b.step("run-test-cli", "Run all CLI integration tests (platforms + subcommands + echo + glue)");
    const run_test_cli_platforms_boxy_step = b.step("run-test-cli-platforms-boxy", "Run the CLI platform tests with --specialize=no");
    const run_test_cli_platforms_arm32musl_step = b.step("run-test-cli-platforms-arm32musl", "Build the int, fx and fx-open platform tests for arm32musl with the dev backend");
    const run_test_cli_platforms_arm32linux_step = b.step("run-test-cli-platforms-arm32linux", "Build the int, fx and fx-open platform tests for arm32linux with the dev backend");
    const run_test_cli_glue_arm32_step = b.step("run-test-cli-glue-arm32", "Run the glue runtime tests with hosts built for arm32musl, under qemu-arm-static");
    const build_test_serialization_sizes_step = b.step("build-test-serialization-sizes", "Build serialization size checks");
    const run_test_serialization_sizes_step = b.step("run-test-serialization-sizes", "Verify Serialized types have platform-independent sizes");
    const build_test_builtin_bake_reproducible_step = b.step("build-test-builtin-bake-reproducible", "Build the builtin compiler the bake reproducibility check runs");
    const run_test_builtin_bake_reproducible_step = b.step("run-test-builtin-bake-reproducible", "Bake the builtins in three separate processes and compare every output byte");
    const build_test_wasm_static_lib_runner_step = b.step("build-test-wasm-static-lib-runner", "Build WASM static library test runner");
    const run_test_wasm_static_lib_step = b.step("run-test-wasm-static-lib", "Run WASM static library test runner");
    const build_test_dylib_step = b.step("build-test-dylib", "Build the shared library loader and its dead-code check");
    const run_test_dylib_step = b.step("run-test-dylib", "Build a Roc shared library and run it through the loader test");
    const build_test_archive_step = b.step("build-test-archive", "Build the Roc static archive consumer and the archive checks");
    const run_test_archive_step = b.step("run-test-archive", "Build a Roc static archive, link a consumer against it, and run it");
    const run_check_machine_code_shim_archive_step = b.step("run-check-machine-code-shim-archive", "Check that the machine-code and interpreter shims keep compiler-private support local");
    const build_coverage_tools_step = b.step("build-coverage-tools", "Build parser coverage tools");
    const run_coverage_parser_step = b.step("run-coverage-parser", "Run parser tests with kcov code coverage");
    const run_minici_step = b.step("minici", "Run a subset of CI build and test steps");
    const run_fmt_zig_step = b.step("run-fmt-zig", "Format all zig code");
    const run_snapshot_tool_step = b.step("run-snapshot-tool", "Run the snapshot tool to update snapshot files");
    const echo_wasm_step = b.step("build-echo-wasm", "Build the echo platform to zig-out/lib/echo/echo.wasm");
    const echo_wasm_archive_step = b.step("build-echo-wasm-archive", "Build echo.wasm and zstd-compress it under zig-out/lib/echo");
    const build_test_echo_wasm_runner_step = b.step("build-test-echo-wasm-runner", "Build the echo.wasm integration test runner");
    const build_test_echo_native_runner_step = b.step("build-test-echo-native-runner", "Build the native echo platform driver that run-test-echo-native runs");
    const run_test_echo_native_step = b.step("run-test-echo-native", "Run echo programs through the native echo platform driver");
    const check_echo_wasm_size_step = b.step("run-check-echo-wasm-size", "Check echo.wasm against the website's asset size limit");
    const build_glue_release_step = b.step("build-glue-release", "Build release-ready glue specs");

    const build_test_hosts_step = b.step("build-test-hosts", "Build test platform host libraries");
    const build_release_step = b.step("build-release", "Build optimized release binary for distribution (ReleaseFast unless -Doptimize is given)");

    // general configuration
    const optimize = b.standardOptimizeOption(.{});
    const target = blk: {
        var default_target_query: std.Target.Query = .{
            .abi = if (builtin.target.os.tag == .linux) .musl else null,
        };

        // Pin baseline x86-64 instead of inheriting the build machine's CPU.
        // This matches the release target (getReleaseTargetQuery), so a build
        // from source runs everywhere a released binary does, and it keeps
        // Valgrind working: Valgrind 3.22 can't emulate the AVX-512 EVEX
        // instructions a native build emits into musl startup code.
        if (builtin.target.cpu.arch == .x86_64) {
            default_target_query.cpu_model = .baseline;
        }

        // Name the macOS version and ABI, as the release target does. A
        // native macOS target makes Zig read the build machine's library
        // paths: its Xcode SDK, or under Nix the store paths in NIX_LDFLAGS,
        // which it records in the roc executable as run-path entries.
        if (builtin.target.os.tag == .macos) {
            default_target_query.os_tag = .macos;
            default_target_query.os_version_min = .{ .semver = roc_target.compiler_host.macos_min };
            default_target_query.abi = .none;
        }

        break :blk withSha256Floor(b, b.standardTargetOptions(.{ .default_target = default_target_query }), optimize);
    };
    const strip_flag = b.option(bool, "strip", "Omit debug information");
    const no_bin = b.option(bool, "no-bin", "Skip emitting binaries (important for fast incremental compilation)") orelse false;
    const trace_eval = b.option(bool, "trace-eval", "Enable detailed evaluation tracing for debugging") orelse false;
    const trace_refcount = b.option(bool, "trace-refcount", "Enable detailed refcount tracing for debugging memory issues") orelse false;
    const platform_filter = b.option([]const u8, "platform", "Filter which test platform to build (e.g., fx, str, int, fx-open)");
    test_fixtures.aliases = selectFixtureTargetAliases(b, target, platform_filter);
    const trace_build = b.option(bool, "trace-build", "Enable detailed build pipeline tracing") orelse false;
    const debug_gpa = b.option(bool, "debug-gpa", "Use the leak-checking DebugAllocator for the roc binary even when libc is linked (default: off, so libc's malloc and its ASan/Valgrind/LD_PRELOAD tooling are used)") orelse false;
    const linker_warnings = b.option(bool, "linker-warnings", "Surface all embedded LLD linker warnings (default: off; suppressed with -w)") orelse false;
    const debug_gpa_traces = b.option(bool, "debug-gpa-traces", "Capture DebugAllocator allocation sites and enable Zig unit-test stack traces (default: off, because capturing traces dominates Debug-build runtime; leaks are detected either way)") orelse false;
    const shared_memory_size = b.option(u64, "shared-memory-size", "Explicitly set shared-memory arena sizes in bytes");
    const print_trmc = b.option(bool, "print-trmc", "Print one line for each transformed TRMC/TCE proc") orelse false;
    const print_ir_after_trmc = b.option(bool, "print-ir-after-trmc", "Print full LIR for each proc transformed by TRMC/TCE") orelse false;
    // Off by default for a Debug compiler: building the table puts a Debug
    // build of the compiler's modules and a run of it (about a minute) on
    // the path to `roc` after every edit to the compiler.
    const embed_builtin_unit = b.option(bool, "embed-builtin-unit", "Embed the Builtin module's Boxy unit in roc (default: on unless Debug)");
    const host_only_flag = b.option(bool, "host-only", "Build roc and test hosts without cross-compilation targets for fast local edit/rebuild/test loops") orelse false;
    const incremental_flag = b.option(bool, "incremental", "Enable per-exe incremental compilation on roc and builtin_compiler (for use with --watch; slower on one-shot builds)") orelse false;
    const dev_diagnostics = b.option(bool, "dev-diagnostics", "Honor the developer-diagnostic environment variables (ROC_LIR_DUMP, ROC_SPEC_CENSUS, ...) in a non-Debug compiler; Debug compilers always honor them") orelse false;
    const llvm_keep_ir = b.option([]const u8, "llvm-keep-ir", "Write statement LLVM IR to this build-time path") orelse "";
    const llvm_keep_bitcode = b.option([]const u8, "llvm-keep-bitcode", "Write merged LLVM bitcode to this build-time path") orelse "";
    const llvm_keep_object = b.option([]const u8, "llvm-keep-object", "Write the temporary LLVM object file to this build-time path") orelse "";
    const test_progress_interval_ms = b.option(u64, "test-progress-interval-ms", "Print non-TTY parallel test progress every N milliseconds; 0 disables it") orelse 0;
    const eval_no_fork = b.option(bool, "eval-no-fork", "Run eval tests in-process instead of through fork isolation") orelse false;
    const eval_time_worker = b.option(bool, "eval-time-worker", "Print eval worker startup timing instrumentation") orelse false;
    const glue_release_tag = b.option([]const u8, "glue-release-tag", "Nightly release tag used in generated glue release metadata");
    const compiler_version_override = b.option([]const u8, "compiler-version", "Report this string as the compiler version instead of <build mode>-<git short sha>; nightly builds pass their release tag");
    if (compiler_version_override) |override| {
        // The version string is also a directory name (install root, cache root), so it is
        // restricted to characters that are a valid path component on every supported OS.
        if (override.len == 0) {
            std.log.err("-Dcompiler-version must not be empty", .{});
            std.process.exit(1);
        }
        for (override) |c| {
            if (!std.ascii.isAlphanumeric(c) and c != '-' and c != '.' and c != '_') {
                std.log.err("-Dcompiler-version may only contain letters, digits, '-', '.' and '_', but got \"{s}\"", .{override});
                std.process.exit(1);
            }
        }
    }
    const enable_valgrind = b.option(bool, "valgrind", "Emit Valgrind client request support") orelse false;
    if (enable_valgrind and (builtin.target.os.tag != .linux or target.result.os.tag != .linux)) {
        std.log.err("-Dvalgrind=true requires a Linux build host and Linux target", .{});
        std.process.exit(1);
    }
    const valgrind_support = if (enable_valgrind) true else null;
    if (shared_memory_size) |size| {
        if (size == 0) {
            std.log.err("-Dshared-memory-size must be greater than 0", .{});
            std.process.exit(1);
        }
    }

    const parsed_args = parseBuildArgs(b);
    const run_args = parsed_args.run_args;
    const test_filters = parsed_args.test_filters;

    // llvm configuration
    // By default, use our bundled LLVM from roc-bootstrap. Users can opt-in to system LLVM
    // (e.g., for AFL++ fuzzing which requires system LLVM).
    const use_system_llvm = b.option(bool, "system-llvm", "Use system-installed LLVM instead of bundled LLVM (required for AFL++)") orelse false;
    const user_llvm_path = b.option([]const u8, "llvm-path", "Path to a custom LLVM installation containing bin, lib and include.");
    const roc_deps_path = b.option([]const u8, "roc-deps-path", "Path to a complete roc-bootstrap target bundle containing include and lib.");
    if ((roc_deps_path != null and (user_llvm_path != null or use_system_llvm)) or
        (user_llvm_path != null and use_system_llvm))
    {
        std.log.err("-Droc-deps-path, -Dllvm-path and -Dsystem-llvm are mutually exclusive", .{});
        std.process.exit(1);
    }
    const dependency_source: DependencySource = if (roc_deps_path) |path|
        .{ .local_bundle = path }
    else if (user_llvm_path) |path|
        .{ .custom_llvm = path }
    else if (use_system_llvm)
        .system_llvm
    else
        .downloaded_bundle;
    const use_system_afl = b.option(bool, "system-afl", "Use the system's AFL++ for fuzzing instead of building AFL++ from source") orelse true;

    if (user_llvm_path) |path| {
        // Even if the llvm backend is not enabled, still add the llvm path.
        // AFL++ may use it for building fuzzing executables.
        b.addSearchPrefix(b.pathJoin(&.{ path, "bin" }));
    }

    // tracy profiler configuration
    const flag_enable_tracy = b.option([]const u8, "tracy", "Enable Tracy integration. Supply path to Tracy source");
    const flag_tracy_callstack = b.option(bool, "tracy-callstack", "Include callstack information with Tracy data. Does nothing if -Dtracy is not provided") orelse false;
    const flag_tracy_allocation = b.option(bool, "tracy-allocation", "Include allocation information with Tracy data. Does nothing if -Dtracy is not provided") orelse (flag_enable_tracy != null);
    const flag_tracy_callstack_depth: u32 = b.option(u32, "tracy-callstack-depth", "Declare callstack depth for Tracy data. Does nothing if -Dtracy_callstack is not provided") orelse 10;
    if (flag_tracy_callstack) {
        std.log.warn("Tracy callstack is enable. This can significantly skew timings, but is important for understanding source location. Be cautious when generating timing and analyzing results.", .{});
    }

    // Create compile time build options
    const build_options = b.addOptions();
    build_options.addOption(bool, "enable_tracy", flag_enable_tracy != null);
    build_options.addOption(bool, "trace_eval", trace_eval);
    build_options.addOption(bool, "trace_refcount", trace_refcount);
    build_options.addOption(bool, "trace_build", trace_build);
    build_options.addOption(bool, "debug_gpa", debug_gpa);
    build_options.addOption(bool, "linker_warnings", linker_warnings);
    build_options.addOption(bool, "debug_gpa_traces", debug_gpa_traces);
    build_options.addOption(bool, "has_shared_memory_size", shared_memory_size != null);
    build_options.addOption(u64, "shared_memory_size", shared_memory_size orelse 0);
    build_options.addOption(bool, "print_trmc", print_trmc);
    build_options.addOption(bool, "print_ir_after_trmc", print_ir_after_trmc);
    build_options.addOption([]const u8, "llvm_keep_ir", llvm_keep_ir);
    build_options.addOption([]const u8, "llvm_keep_bitcode", llvm_keep_bitcode);
    build_options.addOption([]const u8, "llvm_keep_object", llvm_keep_object);
    build_options.addOption(u64, "test_progress_interval_ms", test_progress_interval_ms);
    build_options.addOption(bool, "eval_no_fork", eval_no_fork);
    build_options.addOption(bool, "eval_time_worker", eval_time_worker);
    build_options.addOption(bool, "dev_diagnostics_requested", dev_diagnostics);
    build_options.contents.appendSlice(b.allocator,
        \\/// Whether this compiler honors the developer-diagnostic environment
        \\/// variables (`ROC_LIR_DUMP`, `ROC_SPEC_CENSUS`,
        \\/// `ROC_CTFE_DEMAND_TRACE`, `ROC_DEV_EXCERPT_ROUNDTRIP`,
        \\/// `ROC_TEST_LLVM_OBJECT_COMPILE_COUNT_FILE` and `ROC_BACKGROUND_OBJECTS`). Each executable reads its
        \\/// own optimize mode: a Debug compiler always does, and any other build
        \\/// only with `-Ddev-diagnostics`, so a release compiler reads none of
        \\/// them and carries none of their code.
        \\pub const dev_diagnostics: bool = @import("builtin").mode == .debug or dev_diagnostics_requested;
        \\
    ) catch @panic("OOM");
    const compiler_version_git = getCompilerVersionGit(b);
    const compiler_version_options = b.addOptions();
    compiler_version_options.addOption([]const u8, "compiler_version_git", compiler_version_git);
    const compiler_identity = compilerIdentityFile(b, dependency_source, flag_enable_tracy, incremental_flag, &.{
        b.fmt("enable-tracy={}", .{flag_enable_tracy != null}),
        b.fmt("tracy-allocation={}", .{flag_enable_tracy != null and flag_tracy_allocation}),
        b.fmt("tracy-callstack={}", .{flag_enable_tracy != null and flag_tracy_callstack}),
        b.fmt("tracy-callstack-depth={d}", .{if (flag_enable_tracy != null and flag_tracy_callstack) (if (flag_tracy_callstack_depth > 0) flag_tracy_callstack_depth else 10) else @as(u32, 0)}),
        b.fmt("valgrind={}", .{enable_valgrind}),
        b.fmt("trace-eval={}", .{trace_eval}),
        b.fmt("trace-refcount={}", .{trace_refcount}),
        b.fmt("debug-gpa={}", .{debug_gpa}),
        b.fmt("debug-gpa-traces={}", .{debug_gpa_traces}),
    }) orelse return;
    const compiler_identity_file = compiler_identity.path;
    const compiler_identity_step = compiler_identity.step;
    // Human version metadata is separate from compatibility/build options.
    // Git-only changes must not rebuild host tools or rebake checked builtins.
    // `compiler_version` (e.g. "release-fast-abc12345") is assembled in the generated
    // compiler_version module so its build-mode prefix comes from @import("builtin").mode—the
    // actual optimization level of each compiled binary. The prefix can't be baked here because
    // the version module is shared between the dev `roc` exe (whose mode follows -Doptimize) and the
    // `release` exe (always built ReleaseFast); a single build-time value can't be right for both.
    //
    // -Dcompiler-version replaces the whole string, and is emitted as a string literal so that
    // `compiler_version` keeps the same type either way. Nightly builds pass their release tag
    // (e.g. "nightly-2026-July-31-f5556d8"), because "release-fast-<sha>" tells a user nothing
    // about which nightly they downloaded.
    if (compiler_version_override) |override| {
        compiler_version_options.contents.appendSlice(b.allocator, b.fmt(
            \\
            \\pub const compiler_version = "{s}";
            \\
        , .{override})) catch @panic("OOM");
    } else {
        compiler_version_options.contents.appendSlice(b.allocator,
            \\
            \\pub const compiler_version = @import("std").fmt.comptimePrint("{s}-{s}", .{
            \\    switch (@import("builtin").mode) {
            \\        .debug => "debug",
            \\        .safe => "release-safe",
            \\        .fast => "release-fast",
            \\        .small => "release-small",
            \\    },
            \\    compiler_version_git,
            \\});
            \\
        ) catch @panic("OOM");
    }
    // Shared config for every first-party leak-checking DebugAllocator. Capturing a
    // stack trace per allocation dominates Debug-build runtime (~80% of `roc test`
    // wall time on macOS arm64), so traces are off unless -Ddebug-gpa-traces is
    // passed; leaks are still detected without them. Lives in the generated
    // build_options module because it is imported by everything that instantiates
    // a DebugAllocator, including minimal test platform hosts.
    build_options.contents.appendSlice(b.allocator,
        \\
        \\pub const debug_gpa_stack_trace_frames: usize =
        \\    if (debug_gpa_traces and @import("std").debug.sys_can_stack_trace) 6 else 0;
        \\
        \\/// Appended to leak reports in traceless builds; empty when traces are on.
        \\pub const debug_gpa_leak_hint: []const u8 = if (debug_gpa_stack_trace_frames == 0)
        \\    "note: leak reports above have no allocation-site stack traces; rebuild with `-Ddebug-gpa-traces` to capture them\n"
        \\else
        \\    "";
        \\
        \\/// Deinit-check for leak-checking DebugAllocators: prints the
        \\/// -Ddebug-gpa-traces hint when `check` reports a leak in a traceless
        \\/// build, then returns whether the check passed.
        \\pub fn debugGpaOk(check: @import("std").heap.Check) bool {
        \\    if (check == .leak) {
        \\        @import("std").debug.print("{s}", .{debug_gpa_leak_hint});
        \\    }
        \\    return check == .ok;
        \\}
        \\
    ) catch @panic("OOM");
    build_options.addOption(bool, "enable_tracy_callstack", flag_tracy_callstack);
    build_options.addOption(bool, "enable_tracy_allocation", flag_tracy_allocation);
    build_options.addOption(u32, "tracy_callstack_depth", flag_tracy_callstack_depth);

    // Calculate effective strip value
    // - If strip is explicitly set by user, use that (warn if tracy_callstack is also set)
    // - Otherwise, default to stripping if not debug, unless tracy_callstack is enabled
    const strip: bool = blk: {
        if (strip_flag) |strip_bool| {
            // User explicitly set strip
            if (strip_bool and flag_tracy_callstack) {
                std.log.warn("Both -Dstrip and -Dtracy-callstack are enabled. " ++
                    "Stripping will remove callstack information needed by Tracy.", .{});
            }
            break :blk strip_bool;
        } else {
            // User did not set strip - use defaults
            if (flag_tracy_callstack) {
                // Don't strip when tracy callstack is enabled (preserves debug info)
                break :blk false;
            } else {
                // Default: strip in release modes
                break :blk optimize != .debug;
            }
        }
    };

    // Don't omit frame pointer when tracy callstack is enabled (needed for callstack capture)
    const omit_frame_pointer: ?bool = if (flag_tracy_callstack) false else null;

    // Whether the host can execute binaries built for the configured target.
    // The ABI is deliberately not part of this: Linux builds default to
    // `.musl` (statically linked) while the build runner itself is gnu, and
    // such a binary runs fine on a glibc host.
    const host_can_run_target =
        target.result.os.tag == builtin.target.os.tag and
        target.result.cpu.arch == builtin.target.cpu.arch;

    // This module is also imported by native host tools, whose target differs
    // from the outer build target. Derive the value in each importing binary so
    // cross-target options do not rebuild the unchanged Debug builtin compiler.
    // CPU feature overrides still count as native for real macOS FSEvents.
    build_options.contents.appendSlice(b.allocator, b.fmt(
        \\
        \\pub const target_is_native =
        \\    @import("builtin").target.os.tag == .@"{s}" and
        \\    @import("builtin").target.cpu.arch == .@"{s}" and
        \\    @import("builtin").target.abi == .@"{s}";
        \\
    , .{
        @tagName(builtin.target.os.tag),
        @tagName(builtin.target.cpu.arch),
        @tagName(builtin.target.abi),
    })) catch @panic("OOM");

    // We use zstd for `roc bundle` and `roc unbundle` and downloading .tar.zst bundles.
    const zstd = zstdDependency(b, target, optimize);
    const host_zstd = zstdDependency(b, hostToolTarget(b, optimize), optimize);

    const roc_modules = modules.RocModules.create(b, build_options, compiler_identity_file, zstd);
    const compiler_version_module = compiler_version_options.createModule();
    roc_modules.base.addImport("compiler_version", compiler_version_module);
    roc_modules.lsp.addImport("compiler_version", compiler_version_module);
    {
        // Minimal step that generates `compiler_identity` without building the
        // Roc CLI or unrelated test suites (used by ci/test_build_identity.py
        // and ci/test_compiler_artifact_identity.py).
        const build_compiler_identity_step = b.step("build-compiler-identity", "Generate and type-check the compiler compatibility identity module");
        const probe_files = b.addWriteFiles();
        const probe_root = probe_files.add("compiler_identity_probe.zig",
            \\pub const id = @import("compiler_identity").compiler_compatibility_id;
            \\
        );
        const probe_obj = b.addObject(.{
            .name = "compiler_identity_probe",
            .root_module = b.createModule(.{
                .root_source_file = probe_root,
                .target = hostToolTarget(b, .debug),
                .optimize = .debug,
                .imports = &.{.{ .name = "compiler_identity", .module = roc_modules.compiler_identity }},
            }),
        });
        if (compiler_identity_step) |s| probe_obj.step.dependOn(s);
        build_compiler_identity_step.dependOn(&probe_obj.step);
    }
    const unit_test_runner = UnitTestRunner{
        .path = b.path("src/build/unit_test_runner.zig"),
        .build_options = roc_modules.build_options,
        .zig_default_test_runner = b.createModule(.{
            .root_source_file = b.path("vendor/zig_test_runner.zig"),
            .imports = &.{.{ .name = "stale_borrow_allocator", .module = roc_modules.stale_borrow_allocator }},
        }),
        .shim_io = createShimIoModule(b),
    };

    // The native Boxy runtime object (`roc_desc_*`) for the host target.
    const build_boxy_runtime_step = b.step("build-boxy-runtime", "Build the native Boxy runtime object");
    const boxy_runtime_obj = addBoxyRuntimeObject(b, roc_modules, "roc_boxy_runtime", "src/boxy_runtime/static_lib.zig", target, false);
    build_boxy_runtime_step.dependOn(&b.addInstallArtifact(boxy_runtime_obj, .{ .dest_dir = .{ .override = .{ .custom = "boxy_runtime" } } }).step);

    // Build-time compiler for builtin .roc modules
    //
    // Always rebuild builtins when building roc to ensure they match the compiler.
    // The builtin_compiler is cached by zig, so this only adds overhead when
    // compiler sources actually change.
    const builtin_roc_path = "src/build/roc/Builtin.roc";

    const write_compiled_builtins = b.addWriteFiles();

    // Always regenerate .bin files to ensure they match the current compiler
    const builtin_compiler = createAndRunBuiltinCompiler(b, roc_modules, flag_enable_tracy, &.{builtin_roc_path});
    if (incremental_flag) builtin_compiler.exe.incremental = true;
    const bake_repro = CheckBuiltinBakeReproducibleStep.create(b, builtin_compiler.exe);
    build_test_builtin_bake_reproducible_step.dependOn(&builtin_compiler.exe.step);
    run_test_builtin_bake_reproducible_step.dependOn(build_test_builtin_bake_reproducible_step);
    run_test_builtin_bake_reproducible_step.dependOn(&bake_repro.step);
    write_compiled_builtins.step.dependOn(&builtin_compiler.run.step);

    // Copy tracked outputs from the builtin compiler run step.
    _ = write_compiled_builtins.addCopyFile(
        builtin_compiler.builtin_bin,
        "Builtin.bin",
    );

    // Copy the source Builtin.roc file for embedding
    _ = write_compiled_builtins.addCopyFile(
        b.path(builtin_roc_path),
        "Builtin.roc",
    );

    // Copy the baked CheckedModuleArtifact
    _ = write_compiled_builtins.addCopyFile(
        builtin_compiler.builtin_artifact_bin,
        "Builtin.artifact.bin",
    );

    // Generate compiled_builtins.zig with hardcoded Builtin module.
    // The embedded blobs are copied by Zig at compile time into 16-byte-aligned
    // `const` storage, so runtime code can build views over them directly. An
    // optimized native build (LLVM) places that storage in read-only data, so a
    // write through a view faults; the self-hosted x86_64 backend that Debug
    // builds use places const data in a writable segment. The storage keeps the embedded file's own type (a
    // sentinel-terminated byte array): initializing it from the file is then a
    // reuse of the embedded bytes, whereas coercing them to a plain byte array
    // makes the compiler build the 40 MB value element by element, which takes
    // seconds, holds about 1.5 GB, and crashes zig 0.17.0 once the blobs pass
    // about 45 MB.
    //
    // A root module that declares `roc_compressed_builtins` (see
    // `addCompressedBuiltins`) embeds zstd frames instead: the blobs are about
    // 40 MB raw and 4 MB compressed. The raw files are then only read for their
    // lengths, so they are not linked; the blobs are decompressed into writable
    // storage, and `decompress` must run before any blob is read.
    const builtins_source_str =
        \\const std = @import("std");
        \\const base = @import("base");
        \\const root = @import("root");
        \\const generated_indices = @import("builtin_indices");
        \\
        \\const compressed = @hasDecl(root, "roc_compressed_builtins");
        \\// The zstd decoder needs one spare block of output capacity.
        \\const slack = if (compressed) std.compress.zstd.block_size_max else 0;
        \\
        \\const builtin_bin_raw = @embedFile("Builtin.bin");
        \\const builtin_source_raw = @embedFile("Builtin.roc");
        \\const builtin_artifact_bin_raw = @embedFile("Builtin.artifact.bin");
        \\
        \\/// The raw blobs, in read-only data.
        \\const raw = struct {
        \\    const builtin_bin: [builtin_bin_raw.len:0]u8 align(16) = builtin_bin_raw.*;
        \\    const builtin_artifact_bin: [builtin_artifact_bin_raw.len:0]u8 align(16) = builtin_artifact_bin_raw.*;
        \\};
        \\
        \\/// Writable storage the compressed blobs are decompressed into.
        \\const decompressed_storage = struct {
        \\    var builtin_bin: [builtin_bin_raw.len + slack]u8 align(16) = @splat(0);
        \\    var builtin_source: [builtin_source_raw.len + slack]u8 = @splat(0);
        \\    var builtin_artifact_bin: [builtin_artifact_bin_raw.len + slack]u8 align(16) = @splat(0);
        \\};
        \\
        \\pub const builtin_bin: *align(16) const [builtin_bin_raw.len]u8 = if (compressed)
        \\    decompressed_storage.builtin_bin[0..builtin_bin_raw.len]
        \\else
        \\    raw.builtin_bin[0..builtin_bin_raw.len];
        \\pub const builtin_source: *const [builtin_source_raw.len]u8 = if (compressed)
        \\    decompressed_storage.builtin_source[0..builtin_source_raw.len]
        \\else
        \\    builtin_source_raw;
        \\pub const builtin_artifact_bin: *align(16) const [builtin_artifact_bin_raw.len]u8 = if (compressed)
        \\    decompressed_storage.builtin_artifact_bin[0..builtin_artifact_bin_raw.len]
        \\else
        \\    raw.builtin_artifact_bin[0..builtin_artifact_bin_raw.len];
        \\
        \\var decompressed = !compressed;
        \\
        \\/// Fill the blobs from `root.roc_compressed_builtins`; a no-op once done or
        \\/// when the blobs are embedded raw. Not thread-safe. The frames are data the
        \\/// build wrote into the compiler, so a frame that does not decode to its blob
        \\/// is a compiler invariant (design.md "Cache storage").
        \\pub fn decompress() void {
        \\    if (!compressed) return;
        \\    if (decompressed) return;
        \\    const frames = root.roc_compressed_builtins;
        \\    decompressInto(frames.builtin_bin, &decompressed_storage.builtin_bin, builtin_bin_raw.len);
        \\    decompressInto(frames.builtin_source, &decompressed_storage.builtin_source, builtin_source_raw.len);
        \\    decompressInto(frames.builtin_artifact_bin, &decompressed_storage.builtin_artifact_bin, builtin_artifact_bin_raw.len);
        \\    decompressed = true;
        \\}
        \\
        \\fn decompressInto(frame: []const u8, storage: []u8, len: usize) void {
        \\    var in: std.Io.Reader = .fixed(frame);
        \\    var out: std.Io.Writer = .fixed(storage);
        \\    // The whole output stays buffered, so any window size fits.
        \\    var zstd: std.compress.zstd.Decompress = .init(&in, &.{}, .{ .window_len = std.math.maxInt(u32) });
        \\    const n = zstd.reader.streamRemaining(&out) catch base.invariant("an embedded builtins frame does not decode", .{});
        \\    if (base.checks_cache_contents and n != len) base.invariant("an embedded builtins frame decodes to another length than its blob", .{});
        \\}
        \\
        \\pub const builtin_indices_raw = generated_indices.builtin_indices_raw;
        \\pub fn builtinIndices(comptime CIR: type) CIR.BuiltinIndices {
        \\    return generated_indices.builtinIndices(CIR);
        \\}
        \\pub const builtin_type_registry_hash = generated_indices.builtin_type_registry_hash;
        \\pub const builtin_indices_layout_hash = generated_indices.builtin_indices_layout_hash;
        \\
    ;

    const compiled_builtins_source = write_compiled_builtins.add(
        "compiled_builtins.zig",
        builtins_source_str,
    );

    const compiled_builtins_module = b.createModule(.{
        .root_source_file = compiled_builtins_source,
    });
    compiled_builtins_module.addImport("builtin_indices", b.createModule(.{
        .root_source_file = builtin_compiler.builtin_indices_zig,
    }));
    compiled_builtins_module.addImport("base", roc_modules.base);

    const bytebox = b.dependency("bytebox", .{
        .target = target,
        .optimize = optimize,
    });

    const zig_lints_exe = b.addExecutable(.{
        .name = "zig_lints",
        .root_module = b.createModule(.{
            .root_source_file = b.path("ci/zig_lints.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
        }),
    });
    const tidy_exe = b.addExecutable(.{
        .name = "tidy",
        .root_module = b.createModule(.{
            .root_source_file = b.path("ci/tidy.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
        }),
    });
    const test_wiring_exe = b.addExecutable(.{
        .name = "check_test_wiring",
        .root_module = b.createModule(.{
            .root_source_file = b.path("ci/check_test_wiring.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
        }),
    });
    // Each MiniCI shard runs this from the build artifact before any `zig`
    // command, so it is installed with the other tools. It hashes every file
    // the cache refers to, which is why it is not a debug build.
    //
    // Unlike the other tools it runs on a different machine from the one that
    // built it, and CI runners do not all have the same CPU: a build for
    // `b.graph.host` died of SIGILL on a shard. So it targets the baseline CPU.
    const restamp_zig_cache_exe = b.addExecutable(.{
        .name = "restamp-zig-cache",
        .root_module = b.createModule(.{
            .root_source_file = b.path("ci/restamp_zig_cache.zig"),
            .target = b.resolveTargetQuery(.{ .cpu_model = .baseline }),
            .optimize = .safe,
        }),
    });
    build_check_tools_step.dependOn(&b.addInstallArtifact(restamp_zig_cache_exe, .{}).step);

    const source_bidi_module = b.createModule(.{
        .root_source_file = b.path("src/base/bidi.zig"),
        .target = hostToolTarget(b, .debug),
        .optimize = .debug,
    });
    const source_bidi_root = b.createModule(.{
        .root_source_file = b.path("ci/check_source_bidi.zig"),
        .target = hostToolTarget(b, .debug),
        .optimize = .debug,
    });
    source_bidi_root.addImport("bidi", source_bidi_module);
    const source_bidi_exe = b.addExecutable(.{ .name = "check-source-bidi", .root_module = source_bidi_root });
    const install_source_bidi = b.addInstallArtifact(source_bidi_exe, .{});
    build_check_tools_step.dependOn(&install_source_bidi.step);
    const run_source_bidi = b.addRunArtifact(source_bidi_exe);
    run_source_bidi.step.dependOn(&install_source_bidi.step);
    const source_bidi_tests = b.addTest(.{ .name = "source-bidi-tests", .root_module = source_bidi_root });
    build_check_tools_step.dependOn(&source_bidi_tests.step);
    run_check_source_bidi_step.dependOn(&b.addRunArtifact(source_bidi_tests).step);
    run_check_source_bidi_step.dependOn(&run_source_bidi.step);

    const supported_systems_root = b.createModule(.{
        .root_source_file = b.path("ci/check_supported_systems.zig"),
        .target = hostToolTarget(b, .debug),
        .optimize = .debug,
    });
    supported_systems_root.addImport("roc_target", roc_modules.roc_target);
    const supported_systems_exe = b.addExecutable(.{ .name = "check-supported-systems", .root_module = supported_systems_root });
    const install_supported_systems = b.addInstallArtifact(supported_systems_exe, .{});
    build_check_tools_step.dependOn(&install_supported_systems.step);
    const run_supported_systems = b.addRunArtifact(supported_systems_exe);
    run_supported_systems.step.dependOn(&install_supported_systems.step);
    const supported_systems_tests = b.addTest(.{ .name = "supported-systems-tests", .root_module = supported_systems_root });
    build_check_tools_step.dependOn(&supported_systems_tests.step);
    run_check_supported_systems_step.dependOn(&b.addRunArtifact(supported_systems_tests).step);
    run_check_supported_systems_step.dependOn(&run_supported_systems.step);

    // The arm32 encoding oracle assembles ci/arm32_encoding_oracle.s with the
    // build's own `zig cc`. The regenerate run writes the bytes into the
    // generated encoder tests in the source tree; the `--check` run compares
    // them with that file. The tool's inputs (the `.s` file, `Emit.zig` and
    // the generated file) are not declared to the build, and the regenerate
    // run writes outside its output directory, so both runs set
    // `has_side_effects`.
    const arm32_encoding_oracle_root = b.createModule(.{
        .root_source_file = b.path("ci/arm32_encoding_oracle.zig"),
        .target = hostToolTarget(b, .debug),
        .optimize = .debug,
    });
    const arm32_encoding_oracle_exe = b.addExecutable(.{ .name = "arm32-encoding-oracle", .root_module = arm32_encoding_oracle_root });
    const install_arm32_encoding_oracle = b.addInstallArtifact(arm32_encoding_oracle_exe, .{});
    build_check_tools_step.dependOn(&install_arm32_encoding_oracle.step);
    const arm32_encoding_oracle_tests = b.addTest(.{ .name = "arm32-encoding-oracle-tests", .root_module = arm32_encoding_oracle_root });
    build_check_tools_step.dependOn(&arm32_encoding_oracle_tests.step);
    run_check_arm32_encoding_oracle_step.dependOn(&b.addRunArtifact(arm32_encoding_oracle_tests).step);
    const run_arm32_encoding_oracle_check = b.addRunArtifact(arm32_encoding_oracle_exe);
    run_arm32_encoding_oracle_check.addArg(b.graph.zig_exe);
    _ = run_arm32_encoding_oracle_check.addOutputDirectoryArg("arm32-encoding-oracle");
    run_arm32_encoding_oracle_check.addArg("--check");
    run_arm32_encoding_oracle_check.has_side_effects = true;
    run_arm32_encoding_oracle_check.step.dependOn(&install_arm32_encoding_oracle.step);
    run_check_arm32_encoding_oracle_step.dependOn(&run_arm32_encoding_oracle_check.step);
    const run_arm32_encoding_oracle = b.addRunArtifact(arm32_encoding_oracle_exe);
    run_arm32_encoding_oracle.addArg(b.graph.zig_exe);
    _ = run_arm32_encoding_oracle.addOutputDirectoryArg("arm32-encoding-oracle");
    run_arm32_encoding_oracle.has_side_effects = true;
    run_arm32_encoding_oracle_step.dependOn(&run_arm32_encoding_oracle.step);

    // The arm32 Boxy runtime and builtins objects, which the link smoke tool
    // checks and the linked tests link. `build-ci` builds them with the check
    // tools, so neither run step compiles them.
    const arm32_boxy_runtime_obj = addBoxyRuntimeObject(b, roc_modules, "roc_boxy_runtime_arm32_linked_tests", "src/boxy_runtime/static_lib.zig", b.resolveTargetQuery(roc_target.RocTarget.arm32musl.llvmTargetQuery()), false);
    const arm32_boxy_runtime_bin = runtimeObjectBin(b, arm32_boxy_runtime_obj, arm32_boxy_runtime_obj.getEmittedBin());
    build_check_tools_step.dependOn(&arm32_boxy_runtime_obj.step);
    const arm32_builtins_obj = addBuiltinsObject(b, roc_modules, "roc_builtins_extern_arm32musl", "src/builtins/extern_static_lib.zig", b.resolveTargetQuery(roc_target.RocTarget.arm32musl.llvmTargetQuery()), optimize, true, false);
    const arm32_builtins_bin = runtimeObjectBin(b, arm32_builtins_obj, arm32_builtins_obj.getEmittedBin());
    build_check_tools_step.dependOn(&arm32_builtins_obj.step);

    // The arm32 link smoke tool writes an object with the arm32 encoder and
    // ELF writer, links it with the build's own `zig cc`, and checks what the
    // linker resolved. It does not run the executable; the arm32 linked tests
    // below run it under qemu. It also checks that the arm32 Boxy runtime
    // object leaves nothing but `roc_*` undefined, and that neither runtime
    // object defines an unwind personality routine. The run sets
    // `has_side_effects`, so every invocation reruns the check rather than
    // reporting a cached pass.
    const arm32_link_smoke_root = b.createModule(.{
        .root_source_file = b.path("ci/arm32_link_smoke.zig"),
        .target = hostToolTarget(b, .debug),
        .optimize = .debug,
        .imports = &.{.{ .name = "backend", .module = roc_modules.backend }},
    });
    const arm32_link_smoke_exe = b.addExecutable(.{ .name = "arm32-link-smoke", .root_module = arm32_link_smoke_root });
    const install_arm32_link_smoke = b.addInstallArtifact(arm32_link_smoke_exe, .{});
    build_check_tools_step.dependOn(&install_arm32_link_smoke.step);
    const arm32_link_smoke_tests = b.addTest(.{ .name = "arm32-link-smoke-tests", .root_module = arm32_link_smoke_root });
    build_check_tools_step.dependOn(&arm32_link_smoke_tests.step);
    run_check_arm32_link_smoke_step.dependOn(&b.addRunArtifact(arm32_link_smoke_tests).step);
    const run_arm32_link_smoke = b.addRunArtifact(arm32_link_smoke_exe);
    run_arm32_link_smoke.addArg(b.graph.zig_exe);
    run_arm32_link_smoke.addFileArg(arm32_boxy_runtime_bin);
    run_arm32_link_smoke.addFileArg(arm32_builtins_bin);
    const arm32_link_smoke_dir = run_arm32_link_smoke.addOutputDirectoryArg("arm32-link-smoke");
    run_arm32_link_smoke.has_side_effects = true;
    run_arm32_link_smoke.step.dependOn(&install_arm32_link_smoke.step);
    run_check_arm32_link_smoke_step.dependOn(&run_arm32_link_smoke.step);

    run_check_zig_libc_runtime_step.dependOn(zigLibcRuntimeRelativeCacheCheck(b));

    const minici_exe = b.addExecutable(.{
        .name = "minici",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/minici.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
        }),
    });
    minici_exe.root_module.addImport("build_options", roc_modules.build_options);
    minici_exe.root_module.addImport("roc_target", roc_modules.roc_target);

    const install_zig_lints = b.addInstallArtifact(zig_lints_exe, .{});
    const install_tidy = b.addInstallArtifact(tidy_exe, .{});
    const install_test_wiring = b.addInstallArtifact(test_wiring_exe, .{});
    const install_minici = b.addInstallArtifact(minici_exe, .{});
    build_check_tools_step.dependOn(&install_zig_lints.step);
    build_check_tools_step.dependOn(&install_tidy.step);
    build_check_tools_step.dependOn(&install_test_wiring.step);
    build_check_tools_step.dependOn(&install_minici.step);

    const run_zig_lints = b.addRunArtifact(zig_lints_exe);
    run_zig_lints.step.dependOn(&install_zig_lints.step);
    run_check_zig_lints_step.dependOn(&run_zig_lints.step);

    const run_tidy = b.addRunArtifact(tidy_exe);
    run_tidy.step.dependOn(&install_tidy.step);
    run_check_tidy_step.dependOn(&run_tidy.step);

    const run_git_lints = b.addRunArtifact(tidy_exe);
    run_git_lints.addArg("--git-lints");
    run_git_lints.step.dependOn(&install_tidy.step);
    run_check_git_lints_step.dependOn(&run_git_lints.step);

    const run_test_wiring = b.addRunArtifact(test_wiring_exe);
    run_test_wiring.step.dependOn(&install_test_wiring.step);
    run_check_test_wiring_step.dependOn(&run_test_wiring.step);

    // The wiring check's semantic phase runs every Zig test binary with
    // --listen=- to enumerate the tests each one actually contains (metadata
    // only; no tests execute), then requires every named test decl in src/ to
    // appear in some binary. The binary paths are appended as args at each
    // b.addTest site below. They are only passed when the host can execute
    // the configured target and no --test-filter trimmed the test set;
    // otherwise the checker falls back to its import-level check alone.
    const enumerate_tests_for_wiring_check = host_can_run_target and test_filters.len == 0;

    const run_minici = b.addRunArtifact(minici_exe);
    run_minici.addArg(b.graph.zig_exe);
    for (b.graph.search_prefixes.items) |search_prefix| {
        run_minici.addArg("--search-prefix");
        run_minici.addArg(search_prefix);
    }
    // MiniCI forwards these args to every child `zig build` it runs, so
    // `zig build minici -Ddebug-gpa-traces` gives all child steps traced
    // leak reports (CI re-runs failed leaky jobs this way).
    if (debug_gpa_traces) {
        run_minici.addArg("-Ddebug-gpa-traces");
    }
    if (run_args.len != 0) run_minici.addArgs(run_args);
    run_minici.addPassthruArgs();
    run_minici.step.dependOn(&install_minici.step);
    run_minici_step.dependOn(&run_minici.step);

    roc_modules.compile.addImport("compiled_builtins", compiled_builtins_module);
    roc_modules.eval.addImport("compiled_builtins", compiled_builtins_module);
    roc_modules.eval.addImport("bytebox", bytebox.module("bytebox"));
    roc_modules.lsp.addImport("compiled_builtins", compiled_builtins_module);
    roc_modules.lsp_unit.addImport("compiled_builtins", compiled_builtins_module);
    roc_modules.lsp_integration.addImport("compiled_builtins", compiled_builtins_module);

    const check_test_env_module = b.createModule(.{
        .root_source_file = b.path("src/check/test_env_pkg.zig"),
    });
    check_test_env_module.addImport("tracy", roc_modules.tracy);
    check_test_env_module.addImport("builtins", roc_modules.builtins);
    check_test_env_module.addImport("collections", roc_modules.collections);
    check_test_env_module.addImport("base", roc_modules.base);
    check_test_env_module.addImport("parse", roc_modules.parse);
    check_test_env_module.addImport("types", roc_modules.types);
    check_test_env_module.addImport("can", roc_modules.can);
    check_test_env_module.addImport("reporting", roc_modules.reporting);
    check_test_env_module.addImport("compiled_builtins", compiled_builtins_module);

    // Build wasm32 builtins object at build time so the eval/REPL pipeline can
    // merge real compiled builtins into WASM modules (instead of using host imports).
    // It is compiled for the `wasm32` target's CPU contract, simd128 included.
    const wasm32_resolved_target = b.resolveTargetQuery(roc_target.RocTarget.wasm32.llvmTargetQuery());
    const wasm32_eval_runtime = addEvalWasmRuntimeModules(b, roc_modules, wasm32_resolved_target, "wasm32", optimize);
    const wasm32_builtins_module = wasm32_eval_runtime.builtins;
    roc_modules.eval.addImport("wasm32_builtins", wasm32_builtins_module);
    // The same objects for WebAssembly 1.0, which the evaluator's wasm32v1
    // runs link.
    const wasm32v1_eval_runtime = addEvalWasmRuntimeModules(b, roc_modules, b.resolveTargetQuery(roc_target.RocTarget.wasm32v1.llvmTargetQuery()), "wasm32v1", optimize);
    const wasm32v1_builtins_module = wasm32v1_eval_runtime.builtins;
    roc_modules.eval.addImport("wasm32v1_builtins", wasm32v1_builtins_module);

    // The arm32 linked tests compile small Roc programs for arm32musl, link
    // them with a C host, the arm32 builtins and the arm32 Boxy runtime, and
    // run them under qemu-arm-static, along with the executable the arm32
    // link smoke tool linked. The step needs qemu, so it stays out of the
    // check list; CI builds the tool and runs it where qemu is installed.
    const arm32_linked_root = b.createModule(.{
        .root_source_file = b.path("ci/arm32_linked_tests.zig"),
        .target = hostToolTarget(b, .debug),
        .optimize = .debug,
        .imports = &.{.{ .name = "arm32_link_smoke", .module = arm32_link_smoke_root }},
    });
    const arm32_linked_exe = b.addExecutable(.{ .name = "arm32-linked-tests", .root_module = arm32_linked_root });
    roc_modules.addAll(arm32_linked_exe);
    arm32_linked_exe.step.dependOn(&write_compiled_builtins.step);
    const install_arm32_linked = b.addInstallArtifact(arm32_linked_exe, .{});
    build_check_tools_step.dependOn(&install_arm32_linked.step);
    const run_arm32_linked = b.addRunArtifact(arm32_linked_exe);
    run_arm32_linked.addArg(b.graph.zig_exe);
    run_arm32_linked.addFileArg(arm32_builtins_bin);
    run_arm32_linked.addFileArg(arm32_boxy_runtime_bin);
    run_arm32_linked.addFileArg(arm32_link_smoke_dir.path(b, "arm32_link_smoke"));
    _ = run_arm32_linked.addOutputDirectoryArg("arm32-linked-tests");
    if (run_args.len != 0) run_arm32_linked.addArgs(run_args);
    run_arm32_linked.has_side_effects = true;
    run_check_arm32_linked_step.dependOn(&run_arm32_linked.step);

    // `roc`'s arm32 entry, in a small program that links libc and starts at
    // the same symbol, so the check needs no arm32 `roc`. CI runs it as part
    // of `run-check-arm32-linked`.
    const arm32_cpu_floor_exe = b.addExecutable(.{
        .name = "arm32-cpu-floor-entry",
        .root_module = b.createModule(.{
            .root_source_file = b.path("ci/arm32_cpu_floor_entry.zig"),
            .target = b.resolveTargetQuery(roc_target.RocTarget.arm32musl.llvmTargetQuery()),
            .optimize = .debug,
            .link_libc = true,
            .imports = &.{.{ .name = "arm32_floor_check", .module = b.createModule(.{
                .root_source_file = b.path("src/target/arm32_floor_check.zig"),
            }) }},
        }),
    });
    arm32_cpu_floor_exe.entry = .{ .symbol_name = roc_target.arm32_floor_check.roc_entry_symbol };
    build_check_tools_step.dependOn(&arm32_cpu_floor_exe.step);
    const run_arm32_cpu_floor = b.addSystemCommand(&.{ "bash", "ci/check_arm32_cpu_floor.sh" });
    run_arm32_cpu_floor.addArtifactArg(arm32_cpu_floor_exe);
    run_arm32_cpu_floor.has_side_effects = true;
    run_check_arm32_cpu_floor_step.dependOn(&run_arm32_cpu_floor.step);
    run_check_arm32_linked_step.dependOn(&run_arm32_cpu_floor.step);
    // The same executables, kept with their expected output and run.sh
    // instead of run, so they can be copied to arm32 hardware and run there.
    const keep_arm32_linked = b.addRunArtifact(arm32_linked_exe);
    keep_arm32_linked.addArg(b.graph.zig_exe);
    keep_arm32_linked.addFileArg(arm32_builtins_bin);
    keep_arm32_linked.addFileArg(arm32_boxy_runtime_bin);
    keep_arm32_linked.addFileArg(arm32_link_smoke_dir.path(b, "arm32_link_smoke"));
    const kept_arm32_linked_dir = keep_arm32_linked.addOutputDirectoryArg("arm32-linked");
    keep_arm32_linked.addArg("--keep");
    if (run_args.len != 0) keep_arm32_linked.addArgs(run_args);
    keep_arm32_linked.has_side_effects = true;
    const install_kept_arm32_linked = b.addInstallDirectory(.{
        .source_dir = kept_arm32_linked_dir,
        .install_dir = .prefix,
        .install_subdir = "arm32-linked",
        .exclude_extensions = &.{ ".o", ".c", ".cpp" },
    });
    const clean_kept_arm32_linked = buildChecksRun(b, "remove-dir-tree");
    clean_kept_arm32_linked.addDirectoryArg(.{ .relative = .{ .base = .install_prefix, .sub_path = "arm32-linked" } });
    install_kept_arm32_linked.step.dependOn(&clean_kept_arm32_linked.step);
    build_arm32_linked_step.dependOn(&install_kept_arm32_linked.step);
    // The kept executables, run by their own run.sh as on arm32 hardware, so
    // a broken manifest or script fails here rather than on the device.
    const run_kept_arm32_linked = b.addSystemCommand(&.{"sh"});
    run_kept_arm32_linked.addFileArg(.{ .relative = .{ .base = .install_prefix, .sub_path = "arm32-linked/run.sh" } });
    run_kept_arm32_linked.addArgs(&.{ "qemu-arm-static", "-cpu", "cortex-a9" });
    run_kept_arm32_linked.has_side_effects = true;
    run_kept_arm32_linked.step.dependOn(&install_kept_arm32_linked.step);
    run_check_arm32_linked_kept_step.dependOn(&run_kept_arm32_linked.step);

    // Setup test platform host libraries
    const test_platform_hosts = setupTestPlatforms(b, target, optimize, roc_modules, build_test_hosts_step, strip, omit_frame_pointer, platform_filter, host_only_flag);
    // The Valgrind job runs `roc` on test/str/app.roc and test/int/app.roc
    // from the checkout, which link the hosts for `roc`'s own target, and
    // runs the snapshot tool over every snapshot.
    build_valgrind_step.dependOn(build_roc_step);
    build_valgrind_step.dependOn(build_snapshot_tool_step);
    for ([_][]const u8{ "str", "int" }) |platform_dir| {
        if (test_platform_hosts.nativeHost(platform_dir)) |host_step| {
            build_valgrind_step.dependOn(test_fixtures.publication(&.{host_step}));
        }
    }
    const wasm_host_step = test_platform_hosts.wasm32;
    const wasm_host_fixture_files = b.addWriteFiles();
    _ = wasm_host_fixture_files.addCopyFile(
        test_fixtures.output(wasm_host_step, "test/wasm/platform/targets/wasm32/host.wasm"),
        "host.wasm",
    );
    const wasm_host_fixture_module = b.createModule(.{
        .root_source_file = wasm_host_fixture_files.add(
            "wasm_host_fixture.zig",
            "pub const host_wasm = @embedFile(\"host.wasm\");\n",
        ),
    });
    wasm_host_fixture_files.step.dependOn(wasm_host_step);

    const llvm_codegen_module = b.addModule("llvm_codegen", .{
        .root_source_file = b.path("src/backend/llvm/MonoLlvmCodeGen.zig"),
    });
    llvm_codegen_module.addImport("base", roc_modules.base);
    llvm_codegen_module.addImport("collections", roc_modules.collections);
    llvm_codegen_module.addImport("layout", roc_modules.layout);
    llvm_codegen_module.addImport("backend", roc_modules.backend);
    llvm_codegen_module.addImport("lir", roc_modules.lir);
    llvm_codegen_module.addImport("ctx", roc_modules.ctx);
    llvm_codegen_module.addImport("builtins", roc_modules.builtins);
    llvm_codegen_module.addImport("build_options", roc_modules.build_options);
    llvm_codegen_module.addImport("roc_target", roc_modules.roc_target);
    llvm_codegen_module.addImport("vendor_llvm_ir", roc_modules.vendor_llvm_ir);
    llvm_codegen_module.addImport("proc_record", roc_modules.proc_record);
    llvm_codegen_module.addImport("boxy_runtime", roc_modules.boxy_runtime);

    // On macOS the linked roc executable exports every global symbol of its
    // statically linked LLVM, LLD, Binaryen, zlib and zstd, and dyld walks
    // all of that on every launch—~540M instructions before main() runs
    // (#10992). Every install of the roc CLI for a macOS target goes through
    // this tool, which removes the export trie and weak-bind info and
    // rewrites the ad-hoc code signature. src/cli/macho/DyldExportStrip.zig
    // describes what removing this step would take. The same pass fails the
    // build if the executable loads any dylib outside the OS or carries a
    // run-path search entry.
    const dyld_export_strip_module = b.createModule(.{
        .root_source_file = b.path("src/cli/macho/DyldExportStrip.zig"),
        .imports = &.{
            .{ .name = "base", .module = roc_modules.base },
            .{ .name = "vendor_macho", .module = roc_modules.vendor_macho },
        },
    });
    const strip_macho_exports_tool = b.addExecutable(.{
        .name = "strip_macho_exports",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/strip_macho_exports.zig"),
            .target = hostToolTarget(b, .safe),
            .optimize = .safe,
            .imports = &.{
                .{ .name = "dyld_export_strip", .module = dyld_export_strip_module },
                .{ .name = "build_options", .module = roc_modules.build_options },
            },
        }),
    });

    const roc_exe_target = hostOnlyDebugExeTarget(b, target, optimize, host_only_flag, dependency_source);
    const main_exe_result = addMainExe(b, roc_modules, roc_exe_target, optimize, strip, omit_frame_pointer, dependency_source, flag_enable_tracy, zstd, compiled_builtins_module, write_compiled_builtins, llvm_codegen_module, flag_enable_tracy, test_filters, true, host_only_flag, valgrind_support) orelse return;
    const roc_exe = main_exe_result.exe;
    if (incremental_flag and host_only_flag) roc_exe.incremental = true;
    if (compiler_identity_step) |s| roc_exe.step.dependOn(s);
    const roc_embeds_builtin_unit = embed_builtin_unit orelse (optimize != .debug);
    {
        // The table `roc` carries must hold exactly what `roc` files for the
        // same key (src/build/builtin_unit.zig, `--verify`).
        const units = linkEmbeddedBuiltinUnits(b, roc_modules, write_compiled_builtins, roc_exe, flag_enable_tracy, roc_embeds_builtin_unit);
        const step = b.step("run-test-builtin-unit", "Check that the Builtin unit roc embeds is byte-identical to the one roc builds");
        if (units.verifier) |verifier| {
            const verify = b.addRunArtifact(verifier);
            verify.clearEnvironment();
            verify.addArg("--verify");
            verify.addFileArg(units.table);
            verify.addArg(roc_target.RocTarget.fromStdTarget(target.result).toName());
            _ = verify.addOutputDirectoryArg("cache");
            step.dependOn(&verify.step);
        }
    }
    roc_exe.root_module.addImport("compiler_version", compiler_version_module);
    const fixture_roc = executableRuntimePath(b, roc_exe, strip_macho_exports_tool);
    const fixture_options = b.addOptions();
    // Zig resolves this path against the build runner's directory. Tests run
    // in prepared fixture roots, so they also need the absolute build root.
    fixture_options.addOptionPathUntracked("roc_binary_build_path", fixture_roc);
    fixture_options.addOption([]const u8, "build_root", b.root.joinString(b.allocator, "") catch @panic("OOM"));
    roc_modules.addAll(roc_exe);
    _ = install_and_run_ex(b, no_bin, roc_exe, strip_macho_exports_tool, build_roc_step, run_roc_step, run_args, host_only_flag);

    // Host-only roc compiler for fast local edit/rebuild loops (`zig build roc-debug`).
    // Reuses `roc_exe` when `-Dhost-only=true` is already set; otherwise builds a
    // dedicated host-only binary while `zig build roc` stays unchanged.
    const roc_debug_exe: ?*Step.Compile = if (host_only_flag) blk: {
        build_roc_debug_step.dependOn(build_roc_step);
        break :blk null;
    } else blk: {
        const roc_debug_target = hostOnlyDebugExeTarget(b, target, optimize, true, dependency_source);
        const result = addMainExe(b, roc_modules, roc_debug_target, optimize, strip, omit_frame_pointer, dependency_source, flag_enable_tracy, zstd, compiled_builtins_module, write_compiled_builtins, llvm_codegen_module, flag_enable_tracy, test_filters, false, true, valgrind_support) orelse return;
        const exe = result.exe;
        if (incremental_flag) exe.incremental = true;
        if (compiler_identity_step) |s| exe.step.dependOn(s);
        exe.root_module.addImport("compiler_version", compiler_version_module);
        roc_modules.addAll(exe);
        exe.root_module.addImport("compiled_builtins", compiled_builtins_module);
        exe.step.dependOn(&write_compiled_builtins.step);
        _ = linkEmbeddedBuiltinUnits(b, roc_modules, write_compiled_builtins, exe, flag_enable_tracy, roc_embeds_builtin_unit);
        if (no_bin) {
            build_roc_debug_step.dependOn(&exe.step);
        } else {
            const install_step = addLinkOrInstallDebugExe(b, exe, strip_macho_exports_tool);
            const success_step = PrintBuildSuccessStep.create(b);
            success_step.step.dependOn(install_step);
            build_roc_debug_step.dependOn(&success_step.step);
        }
        break :blk exe;
    };

    const run_builtin_format = b.addRunArtifact(roc_exe);
    run_builtin_format.addArgs(&.{ "fmt", "--check", "src/build/roc/Builtin.roc" });
    run_builtin_format.step.dependOn(build_roc_step);
    run_check_builtin_format_step.dependOn(&run_builtin_format.step);

    const run_simd_codegen_check = b.addSystemCommand(&.{ "bash", "ci/check_simd_codegen.sh" });
    run_simd_codegen_check.addFileArg(fixture_roc);
    run_simd_codegen_check.setCwd(test_fixtures.cachedRoot(&.{build_test_hosts_step}));
    run_simd_codegen_check.step.dependOn(build_test_hosts_step);
    run_check_simd_codegen_step.dependOn(&run_simd_codegen_check.step);

    const run_baseline_codegen_check = b.addSystemCommand(&.{ "bash", "ci/check_baseline_codegen.sh" });
    run_baseline_codegen_check.addFileArg(fixture_roc);
    run_baseline_codegen_check.setCwd(test_fixtures.cachedRoot(&.{build_test_hosts_step}));
    run_baseline_codegen_check.step.dependOn(build_test_hosts_step);
    run_check_baseline_codegen_step.dependOn(&run_baseline_codegen_check.step);

    const run_match_extension_codegen_check = b.addSystemCommand(&.{ "bash", "ci/check_match_extension_codegen.sh" });
    run_match_extension_codegen_check.addFileArg(fixture_roc);
    run_match_extension_codegen_check.setCwd(test_fixtures.cachedRoot(&.{build_test_hosts_step}));
    run_match_extension_codegen_check.step.dependOn(build_test_hosts_step);
    run_check_match_extension_codegen_step.dependOn(&run_match_extension_codegen_check.step);

    const run_str_eq_same_allocation_check = b.addSystemCommand(&.{ "bash", "ci/check_str_eq_same_allocation.sh" });
    run_str_eq_same_allocation_check.addFileArg(fixture_roc);
    run_str_eq_same_allocation_check.setCwd(test_fixtures.cachedRoot(&.{build_test_hosts_step}));
    run_str_eq_same_allocation_check.step.dependOn(build_test_hosts_step);
    run_check_str_eq_same_allocation_step.dependOn(&run_str_eq_same_allocation_check.step);

    const run_dev_range_loop_cost_check = b.addSystemCommand(&.{ "bash", "ci/check_dev_range_loop_cost.sh" });
    run_dev_range_loop_cost_check.addFileArg(fixture_roc);
    run_dev_range_loop_cost_check.setCwd(test_fixtures.cachedRoot(&.{}));
    run_check_dev_range_loop_cost_step.dependOn(&run_dev_range_loop_cost_check.step);

    const run_record_consumer_copies_check = b.addSystemCommand(&.{ "bash", "ci/check_record_consumer_copies.sh" });
    run_record_consumer_copies_check.addFileArg(fixture_roc);
    run_record_consumer_copies_check.setCwd(test_fixtures.cachedRoot(&.{}));
    run_check_record_consumer_copies_step.dependOn(&run_record_consumer_copies_check.step);

    const run_arm32_programs_check = b.addSystemCommand(&.{ "bash", "ci/check_arm32_programs.sh" });
    run_arm32_programs_check.addFileArg(fixture_roc);
    run_arm32_programs_check.setCwd(test_fixtures.cachedRoot(&.{build_test_hosts_step}));
    run_arm32_programs_check.step.dependOn(build_test_hosts_step);
    run_check_arm32_programs_step.dependOn(&run_arm32_programs_check.step);

    // Glue ABI locks compile the generated bindings themselves. Zig is checked
    // for every native architecture/OS plus arm32 Linux and wasm, C is checked
    // against the vector-heavy layout probe over the same matrix, and Rust is
    // checked for the configured native target plus wasm, and on Linux for
    // arm32 (rustc requires an installed core library for each cross target).
    // Native integration tests execute all three languages in both directions
    // on each CI host OS/architecture.
    //
    // The Zig locks and the lock generator are compile steps, so they belong to
    // `build-check-glue-abi`. The C and Rust locks stay with the run step: they
    // are commands that need a C library for every target and a Rust toolchain.
    {
        const glue_inputs = b.addWriteFiles();
        _ = glue_inputs.addCopyDirectory(b.path("src/glue"), "src/glue", .{ .include_extensions = &.{".roc"} });
        _ = glue_inputs.addCopyDirectory(b.path("test/fx/platform"), "test/fx/platform", .{ .include_extensions = &.{".roc"} });
        _ = glue_inputs.addCopyDirectory(b.path("test/glue/layout-probe"), "test/glue/layout-probe", .{ .include_extensions = &.{".roc"} });
        _ = glue_inputs.addCopyDirectory(b.path("test/glue/tag-union-layouts"), "test/glue/tag-union-layouts", .{ .include_extensions = &.{".roc"} });
        _ = glue_inputs.addCopyDirectory(b.path("test/glue/arm32-zig-struct-args"), "test/glue/arm32-zig-struct-args", .{ .include_extensions = &.{".roc"} });
        const glue_root = glue_inputs.getDirectory();
        // Every `roc glue` run here follows `build_roc_step`, for the reason
        // given at `addWasmStaticLibAppBuild`: a run hashes `roc` by its
        // installed path once it is installed. Without the edge the key
        // depended on whether the requested step installed `roc`, so
        // `run-check-glue-abi` regenerated the bindings `build-ci` had already
        // generated and recompiled every lock against the new directory.
        const run_glue_abi = b.addRunArtifact(roc_exe);
        run_glue_abi.step.dependOn(build_roc_step);
        run_glue_abi.addArgs(&.{ "glue", "--no-cache" });
        run_glue_abi.addFileArg(glue_root.path(b, "src/glue/src/ZigGlue.roc"));
        const glue_abi_dir = run_glue_abi.addOutputDirectoryArg("glue-zig-abi");
        run_glue_abi.addFileArg(glue_root.path(b, "test/fx/platform/main.roc"));
        // WriteFiles hashes the complete import tree, including membership.

        const run_zig_union_layouts = b.addRunArtifact(roc_exe);
        run_zig_union_layouts.step.dependOn(build_roc_step);
        run_zig_union_layouts.addArgs(&.{ "glue", "--no-cache" });
        run_zig_union_layouts.addFileArg(glue_root.path(b, "src/glue/src/ZigGlue.roc"));
        const zig_union_layouts_dir = run_zig_union_layouts.addOutputDirectoryArg("glue-zig-union-layouts");
        run_zig_union_layouts.addFileArg(glue_root.path(b, "test/glue/tag-union-layouts/main.roc"));

        const run_zig_struct_args = b.addRunArtifact(roc_exe);
        run_zig_struct_args.step.dependOn(build_roc_step);
        run_zig_struct_args.addArgs(&.{ "glue", "--no-cache" });
        run_zig_struct_args.addFileArg(glue_root.path(b, "src/glue/src/ZigGlue.roc"));
        const zig_struct_args_dir = run_zig_struct_args.addOutputDirectoryArg("glue-zig-arm32-struct-args");
        run_zig_struct_args.addFileArg(glue_root.path(b, "test/glue/arm32-zig-struct-args/main.roc"));

        const lock_targets = [_]struct { name: []const u8, target: std.Build.ResolvedTarget }{
            .{ .name = "x64_linux", .target = b.resolveTargetQuery(.{ .cpu_arch = .x86_64, .os_tag = .linux, .abi = .musl }) },
            .{ .name = "arm64_linux", .target = b.resolveTargetQuery(.{ .cpu_arch = .aarch64, .os_tag = .linux, .abi = .musl }) },
            .{ .name = "x64_macos", .target = b.resolveTargetQuery(.{ .cpu_arch = .x86_64, .os_tag = .macos }) },
            .{ .name = "arm64_macos", .target = b.resolveTargetQuery(.{ .cpu_arch = .aarch64, .os_tag = .macos }) },
            .{ .name = "x64_windows", .target = b.resolveTargetQuery(.{ .cpu_arch = .x86_64, .os_tag = .windows, .abi = .msvc }) },
            .{ .name = "arm64_windows", .target = b.resolveTargetQuery(.{ .cpu_arch = .aarch64, .os_tag = .windows, .abi = .msvc }) },
            .{ .name = "arm32_linux", .target = b.resolveTargetQuery(roc_target.RocTarget.arm32musl.llvmTargetQuery()) },
            .{ .name = "wasm32", .target = b.resolveTargetQuery(.{ .cpu_arch = .wasm32, .os_tag = .freestanding, .abi = .none }) },
        };
        for (lock_targets) |lock_target| {
            const lock_obj = b.addObject(.{
                .name = b.fmt("glue_zig_abi_lock_{s}", .{lock_target.name}),
                .root_module = b.createModule(.{
                    .root_source_file = b.path("test/glue/zig_abi_lock.zig"),
                    .target = lock_target.target,
                    .optimize = optimize,
                }),
            });
            lock_obj.root_module.addImport("builtins", roc_modules.builtins);
            lock_obj.root_module.addAnonymousImport("glue_abi", .{
                .root_source_file = glue_abi_dir.path(b, "roc_platform_abi.zig"),
            });
            build_check_glue_abi_step.dependOn(&lock_obj.step);

            const union_lock_obj = b.addObject(.{
                .name = b.fmt("glue_zig_union_layouts_{s}", .{lock_target.name}),
                .root_module = b.createModule(.{
                    .root_source_file = b.path("test/glue/tag-union-layouts/compile_lock.zig"),
                    .target = lock_target.target,
                    .optimize = optimize,
                }),
            });
            union_lock_obj.root_module.addAnonymousImport("glue_abi", .{
                .root_source_file = zig_union_layouts_dir.path(b, "roc_platform_abi.zig"),
            });
            build_check_glue_abi_step.dependOn(&union_lock_obj.step);

            const struct_args_lock_obj = b.addObject(.{
                .name = b.fmt("glue_zig_arm32_struct_args_{s}", .{lock_target.name}),
                .root_module = b.createModule(.{
                    .root_source_file = b.path("test/glue/arm32-zig-struct-args/compile_lock.zig"),
                    .target = lock_target.target,
                    .optimize = optimize,
                }),
            });
            struct_args_lock_obj.root_module.addAnonymousImport("glue_abi", .{
                .root_source_file = zig_struct_args_dir.path(b, "roc_platform_abi.zig"),
            });
            build_check_glue_abi_step.dependOn(&struct_args_lock_obj.step);

            // In a test build the generated file cannot see the root's list of
            // hosted functions written in C, and must compile without it.
            if (lock_target.target.result.cpu.arch == .arm) {
                const struct_args_lock_test = b.addTest(.{
                    .name = b.fmt("glue_zig_arm32_struct_args_test_{s}", .{lock_target.name}),
                    .root_module = struct_args_lock_obj.root_module,
                });
                build_check_glue_abi_step.dependOn(&struct_args_lock_test.step);
            }
        }

        // Zig 0.17 passes some arguments off the C ABI on 32-bit Arm, and the
        // generated Zig refuses them there. Each of these compiles must stop
        // with the refusal for every symbol it names. They are commands, so
        // they belong to the run step.
        const struct_args_refusals = [_]struct { root: []const u8, messages: []const []const u8 }{
            .{ .root = "test/glue/arm32-zig-struct-args/compile_error_hosted.zig", .messages = &.{
                "roc_greet (Calls.greet!): Zig 0.17 cannot implement this hosted function on 32-bit Arm.",
                "roc_then_u32 (Calls.then_u32!): Zig 0.17 cannot implement this hosted function on 32-bit Arm.",
                "roc_padded (Calls.padded!): Zig 0.17 cannot implement this hosted function on 32-bit Arm.",
                "roc_large (Calls.large!): Zig 0.17 cannot implement this hosted function on 32-bit Arm.",
                "roc_i128_after_floats (Calls.i128_after_floats!): Zig 0.17 cannot implement this hosted function on 32-bit Arm.",
            } },
            .{ .root = "test/glue/arm32-zig-struct-args/compile_error_provided.zig", .messages = &.{
                "roc_named_result (named_result): Zig 0.17 cannot call this Roc function on 32-bit Arm.",
            } },
        };
        // The expects in ZigGlue.roc pin where each argument lands both ways.
        const run_zig_glue_expects = b.addRunArtifact(roc_exe);
        run_zig_glue_expects.step.dependOn(build_roc_step);
        run_zig_glue_expects.addArgs(&.{ "test", "--opt=interpreter" });
        run_zig_glue_expects.addFileArg(glue_root.path(b, "src/glue/src/ZigGlue.roc"));
        run_zig_glue_expects.expectExitCode(0);
        run_check_glue_abi_step.dependOn(&run_zig_glue_expects.step);

        for (struct_args_refusals) |refusal| {
            const compile_refusal = b.addSystemCommand(&.{ b.graph.zig_exe, "build-obj", "-fno-emit-bin", "-target", "arm-linux-musleabihf", "-mcpu=generic+v7a+vfp3+neon", "--dep", "glue_abi" });
            compile_refusal.addPrefixedFileArg("-Mroot=", b.path(refusal.root));
            compile_refusal.addPrefixedFileArg("-Mglue_abi=", zig_struct_args_dir.path(b, "roc_platform_abi.zig"));
            compile_refusal.expectExitCode(1);
            for (refusal.messages) |message| compile_refusal.addCheck(.{ .expect_stderr_match = message });
            run_check_glue_abi_step.dependOn(&compile_refusal.step);
        }

        const run_c_glue_abi = b.addRunArtifact(roc_exe);
        run_c_glue_abi.step.dependOn(build_roc_step);
        run_c_glue_abi.addArgs(&.{ "glue", "--no-cache" });
        run_c_glue_abi.addFileArg(glue_root.path(b, "src/glue/src/CGlue.roc"));
        const c_glue_abi_dir = run_c_glue_abi.addOutputDirectoryArg("glue-c-abi");
        run_c_glue_abi.addFileArg(glue_root.path(b, "test/glue/layout-probe/main.roc"));

        const run_rust_glue_abi = b.addRunArtifact(roc_exe);
        run_rust_glue_abi.step.dependOn(build_roc_step);
        run_rust_glue_abi.addArgs(&.{ "glue", "--no-cache" });
        run_rust_glue_abi.addFileArg(glue_root.path(b, "src/glue/src/RustGlue.roc"));
        const rust_glue_abi_dir = run_rust_glue_abi.addOutputDirectoryArg("glue-rust-abi");
        run_rust_glue_abi.addFileArg(glue_root.path(b, "test/glue/layout-probe/main.roc"));

        // Debug: the one run takes milliseconds, so an optimized build only
        // adds compile time.
        const foreign_abi_generator = b.addExecutable(.{
            .name = "generate_foreign_abi_lock",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/glue/generate_abi_lock.zig"),
                .target = hostToolTarget(b, .debug),
                .optimize = .debug,
                .imports = &.{.{ .name = "builtins", .module = roc_modules.builtins }},
            }),
        });
        build_check_glue_abi_step.dependOn(&foreign_abi_generator.step);
        run_check_glue_abi_step.dependOn(build_check_glue_abi_step);
        const generate_foreign_lock = b.addRunArtifact(foreign_abi_generator);
        const canonical_header = generate_foreign_lock.addOutputFileArg("canonical_host_abi.h");
        generate_foreign_lock.addFileArg(rust_glue_abi_dir.path(b, "roc_platform_abi.rs"));
        const rust_with_canonical_lock = generate_foreign_lock.addOutputFileArg("roc_platform_abi_lock.rs");

        // `mcpu` pins a target's CPU floor, so the lock does not depend on
        // the C compiler's default CPU for the target (arm32's needs NEON).
        const c_lock_targets = [_]struct { name: []const u8, triple: []const u8, simd128: bool, mcpu: ?[]const u8 = null }{
            .{ .name = "x64_linux", .triple = "x86_64-linux-musl", .simd128 = false },
            .{ .name = "arm64_linux", .triple = "aarch64-linux-musl", .simd128 = false },
            .{ .name = "x64_macos", .triple = "x86_64-macos", .simd128 = false },
            .{ .name = "arm64_macos", .triple = "aarch64-macos", .simd128 = false },
            .{ .name = "x64_windows", .triple = "x86_64-windows-msvc", .simd128 = false },
            .{ .name = "arm64_windows", .triple = "aarch64-windows-msvc", .simd128 = false },
            .{ .name = "arm32_linux", .triple = "arm-linux-musleabihf", .simd128 = false, .mcpu = "generic+v7a+vfp3+neon" },
            .{ .name = "wasm32", .triple = "wasm32-freestanding", .simd128 = true },
        };
        for (c_lock_targets) |lock_target| {
            const compile_c_lock = b.addSystemCommand(&.{
                "zig",
                "cc",
                "-target",
                lock_target.triple,
                "-std=c11",
                "-Wall",
                "-Wextra",
                "-Werror",
                "-c",
            });
            if (lock_target.simd128) compile_c_lock.addArg("-msimd128");
            if (lock_target.mcpu) |mcpu| compile_c_lock.addArg(b.fmt("-mcpu={s}", .{mcpu}));
            compile_c_lock.addArg("-I");
            compile_c_lock.addDirectoryArg(c_glue_abi_dir);
            compile_c_lock.addArg("-I");
            compile_c_lock.addDirectoryArg(canonical_header.dirname());
            compile_c_lock.addFileArg(b.path("test/glue/c_abi_compile_lock.c"));
            compile_c_lock.addArg("-o");
            _ = compile_c_lock.addOutputFileArg(b.fmt("c-abi-lock-{s}.o", .{lock_target.name}));
            run_check_glue_abi_step.dependOn(&compile_c_lock.step);
        }

        const run_rust_union_layouts = b.addRunArtifact(roc_exe);
        run_rust_union_layouts.step.dependOn(build_roc_step);
        run_rust_union_layouts.addArgs(&.{ "glue", "--no-cache" });
        run_rust_union_layouts.addFileArg(glue_root.path(b, "src/glue/src/RustGlue.roc"));
        const rust_union_layouts_dir = run_rust_union_layouts.addOutputDirectoryArg("glue-rust-union-layouts");
        run_rust_union_layouts.addFileArg(glue_root.path(b, "test/glue/tag-union-layouts/main.roc"));

        const rust_union_lock_files = b.addWriteFiles();
        _ = rust_union_lock_files.addCopyFile(rust_union_layouts_dir.path(b, "roc_platform_abi.rs"), "roc_platform_abi.rs");
        const rust_union_lock_source = rust_union_lock_files.addCopyFile(b.path("test/glue/tag-union-layouts/compile_lock.rs"), "compile_lock.rs");

        const native_arch = target.result.cpu.arch;
        const native_rust_target: ?[]const u8 = switch (roc_target.classifyOs(target.result.os.tag)) {
            .linux => if (native_arch == .x86_64) "x86_64-unknown-linux-musl" else if (native_arch == .aarch64) "aarch64-unknown-linux-musl" else null,
            .macos => if (native_arch == .x86_64) "x86_64-apple-darwin" else if (native_arch == .aarch64) "aarch64-apple-darwin" else null,
            .windows => if (native_arch == .x86_64) "x86_64-pc-windows-msvc" else if (native_arch == .aarch64) "aarch64-pc-windows-msvc" else null,
            .freebsd, .openbsd, .netbsd, .other => null,
        };
        // Stable Rust has no NEON vector types on 32-bit Arm, so RustGlue
        // refuses a platform that exchanges vectors there. The arm32 ABI lock
        // uses the fx platform, which exchanges none (layout-probe does); the
        // tag-union-layouts lock, which exchanges none either, runs for arm32
        // too. Both run when the build target is Linux, whose CI installs the
        // Rust target (setup-rust).
        const run_rust_fx_glue = b.addRunArtifact(roc_exe);
        run_rust_fx_glue.step.dependOn(build_roc_step);
        run_rust_fx_glue.addArgs(&.{ "glue", "--no-cache" });
        run_rust_fx_glue.addFileArg(glue_root.path(b, "src/glue/src/RustGlue.roc"));
        const rust_fx_glue_dir = run_rust_fx_glue.addOutputDirectoryArg("glue-rust-fx");
        run_rust_fx_glue.addFileArg(glue_root.path(b, "test/fx/platform/main.roc"));
        const generate_fx_foreign_lock = b.addRunArtifact(foreign_abi_generator);
        _ = generate_fx_foreign_lock.addOutputFileArg("canonical_host_abi.h");
        generate_fx_foreign_lock.addFileArg(rust_fx_glue_dir.path(b, "roc_platform_abi.rs"));
        const rust_fx_with_canonical_lock = generate_fx_foreign_lock.addOutputFileArg("roc_platform_abi_lock.rs");

        const RustLockTarget = struct { name: []const u8, triple: []const u8, simd128: bool, lock: std.Build.LazyPath };
        const rust_lock_targets = [_]?RustLockTarget{
            if (native_rust_target) |triple| .{ .name = "native", .triple = triple, .simd128 = false, .lock = rust_with_canonical_lock } else null,
            .{ .name = "wasm32", .triple = "wasm32-unknown-unknown", .simd128 = true, .lock = rust_with_canonical_lock },
            if (roc_target.classifyOs(target.result.os.tag) == .linux) .{ .name = "arm32", .triple = "armv7-unknown-linux-musleabihf", .simd128 = false, .lock = rust_fx_with_canonical_lock } else null,
        };
        for (rust_lock_targets) |maybe_lock_target| {
            const lock_target = maybe_lock_target orelse continue;
            const compile_rust_lock = b.addSystemCommand(&.{
                "rustc",
                "--edition=2021",
                "-D",
                "warnings",
                "--crate-type=lib",
                "--emit=metadata",
                "--cfg",
                "no_roc_std_helpers",
                "--target",
                lock_target.triple,
            });
            if (lock_target.simd128) compile_rust_lock.addArgs(&.{ "-C", "target-feature=+simd128" });
            compile_rust_lock.addFileArg(lock_target.lock);
            compile_rust_lock.addArg("-o");
            _ = compile_rust_lock.addOutputFileArg(b.fmt("rust-abi-lock-{s}.rmeta", .{lock_target.name}));
            run_check_glue_abi_step.dependOn(&compile_rust_lock.step);

            const compile_rust_union_lock = b.addSystemCommand(&.{
                "rustc",
                "--edition=2021",
                "-D",
                "warnings",
                "--crate-type=lib",
                "--emit=metadata",
                "--cfg",
                "no_roc_std_helpers",
                "--target",
                lock_target.triple,
            });
            compile_rust_union_lock.addFileArg(rust_union_lock_source);
            compile_rust_union_lock.addArg("-o");
            _ = compile_rust_union_lock.addOutputFileArg(b.fmt("rust-union-layouts-{s}.rmeta", .{lock_target.name}));
            run_check_glue_abi_step.dependOn(&compile_rust_union_lock.step);
        }
    }

    var release_exe_for_llvm_embedded: ?*Step.Compile = null;

    // Release build with platform-optimal settings
    {
        const release_target = b.resolveTargetQuery(getReleaseTargetQuery(b, target));
        // ReleaseFast unless `-Doptimize` is given explicitly, e.g. ReleaseSafe
        // for the memory-safe nightlies. An omitted `-Doptimize` resolves to
        // `.debug` too, so only `user_input_options` tells the two apart.
        const release_optimize: OptimizeMode = if (b.user_input_options.contains("optimize")) optimize else .fast;
        // Create a release-specific zstd dependency with release settings
        const release_zstd = zstdDependency(b, release_target, release_optimize);
        const release_exe_result = addMainExe(
            b,
            roc_modules,
            release_target,
            release_optimize,
            true, // Always strip for release
            null, // Default frame pointer handling
            dependency_source,
            null, // No tracy for release
            release_zstd,
            compiled_builtins_module,
            write_compiled_builtins,
            llvm_codegen_module,
            null, // No tracy
            test_filters,
            false,
            false,
            valgrind_support,
        );
        if (release_exe_result) |result| {
            const exe = result.exe;
            if (incremental_flag) exe.incremental = true;
            if (compiler_identity_step) |s| exe.step.dependOn(s);
            exe.root_module.addImport("compiler_version", compiler_version_module);
            roc_modules.addAll(exe);
            exe.root_module.addImport("compiled_builtins", compiled_builtins_module);
            exe.step.dependOn(&write_compiled_builtins.step);
            _ = linkEmbeddedBuiltinUnits(b, roc_modules, write_compiled_builtins, exe, null, embed_builtin_unit orelse (release_optimize != .debug));
            release_exe_for_llvm_embedded = exe;
            build_release_step.dependOn(addInstallMaybeStrippedExe(b, exe, strip_macho_exports_tool));
            build_release_step.dependOn(addBuildPathCheck(b, exe.getEmittedBin()));
        }
    }

    const cli_test_options = b.addOptions();
    cli_test_options.addOption(bool, "binaryen", dependency_source.isBundled());
    // Whether the `roc` the CLI tests run serves the Builtin's unit from its
    // embedded table (design.md "Embedded Units") instead of building it.
    cli_test_options.addOption(bool, "roc_embeds_builtin_unit", roc_embeds_builtin_unit);
    // Whether `roc` was built without cross-compilation targets (`-Dhost-only`).
    cli_test_options.addOption(bool, "host_only", host_only_flag);

    // CLI integration tests: one harness-backed runner covers platforms,
    // subcommands, echo, and glue. Focus locally with:
    //   zig build run-test-cli -- --suite echo --filter "case name"
    if (!no_bin) {
        const parallel_cli_runner_exe = b.addExecutable(.{
            .name = "parallel_cli_runner",
            .root_module = b.createModule(.{
                .root_source_file = b.path("src/cli/test/parallel_cli_runner.zig"),
                // The compiler's cache directories are named by an identity
                // that includes its build target, and the cases that inspect
                // them compute the same identity from the runner's own.
                .target = roc_exe_target,
                .optimize = optimize,
                .imports = &.{
                    .{ .name = "base", .module = roc_modules.base },
                    .{ .name = "test_harness", .module = createTestHarnessModule(b, roc_modules) },
                    .{ .name = "collections", .module = roc_modules.collections },
                    .{ .name = "backend", .module = roc_modules.backend },
                    .{ .name = "builtins", .module = roc_modules.builtins },
                    .{ .name = "bytebox", .module = bytebox.module("bytebox") },
                    .{ .name = "build_options", .module = roc_modules.build_options },
                    .{ .name = "compiler_identity", .module = roc_modules.compiler_identity },
                    .{ .name = "roc_target", .module = roc_modules.roc_target },
                    .{ .name = "msvc_runtime", .module = b.createModule(.{ .root_source_file = b.path("src/echo_platform/msvc_runtime.zig") }) },
                    .{ .name = "artifact_store", .module = b.createModule(.{ .root_source_file = b.path("src/compile/artifact_store.zig"), .imports = &.{.{ .name = "base", .module = roc_modules.base }} }) },
                },
            }),
        });
        parallel_cli_runner_exe.root_module.addImport("shim_io", createShimIoModule(b));
        parallel_cli_runner_exe.root_module.link_libc = true;
        parallel_cli_runner_exe.root_module.addOptions("fixture_options", fixture_options);
        parallel_cli_runner_exe.root_module.addOptions("cli_test_options", cli_test_options);
        build_test_cli_runners_step.dependOn(&parallel_cli_runner_exe.step);

        const run_cli = b.addRunArtifact(parallel_cli_runner_exe);
        run_cli.addFileArg(fixture_roc);
        run_cli.setCwd(test_fixtures.cachedRoot(&.{build_test_hosts_step}));
        run_cli.addDirectoryArg2(test_fixtures.scratchDirectory(), .{ .prefix = "--scratch-root=", .make_absolute = true });
        for (test_filters) |f| {
            run_cli.addArg("--filter");
            run_cli.addArg(f);
        }
        if (run_args.len != 0) run_cli.addArgs(run_args);
        run_cli.addPassthruArgs();
        run_cli.step.dependOn(build_test_hosts_step);
        run_test_cli_step.dependOn(&run_cli.step);

        // The platform suite again under the non-specializing strategy, which
        // every other CLI job selects case by case.
        const run_cli_platforms_boxy = b.addRunArtifact(parallel_cli_runner_exe);
        run_cli_platforms_boxy.addFileArg(fixture_roc);
        run_cli_platforms_boxy.setCwd(test_fixtures.cachedRoot(&.{build_test_hosts_step}));
        run_cli_platforms_boxy.addDirectoryArg2(test_fixtures.scratchDirectory(), .{ .prefix = "--scratch-root=", .make_absolute = true });
        run_cli_platforms_boxy.addArgs(&.{ "--suite", "platforms", "--specialize=no" });
        for (test_filters) |f| {
            run_cli_platforms_boxy.addArg("--filter");
            run_cli_platforms_boxy.addArg(f);
        }
        if (run_args.len != 0) run_cli_platforms_boxy.addArgs(run_args);
        run_cli_platforms_boxy.addPassthruArgs();
        run_cli_platforms_boxy.step.dependOn(build_test_hosts_step);
        run_test_cli_platforms_boxy_step.dependOn(&run_cli_platforms_boxy.step);

        // The int, fx and fx-open platform tests cross-built for each arm32
        // target, and not run. `run-check-arm32-programs` runs arm32musl
        // programs under qemu; arm32linux ones need the target's dynamic
        // loader.
        for (
            [_][]const u8{ "arm32musl", "arm32linux" },
            [_]*Step{ run_test_cli_platforms_arm32musl_step, run_test_cli_platforms_arm32linux_step },
        ) |arm32_target, step| {
            const run_cli_platforms_arm32 = b.addRunArtifact(parallel_cli_runner_exe);
            run_cli_platforms_arm32.addFileArg(fixture_roc);
            run_cli_platforms_arm32.setCwd(test_fixtures.cachedRoot(&.{build_test_hosts_step}));
            run_cli_platforms_arm32.addDirectoryArg2(test_fixtures.scratchDirectory(), .{ .prefix = "--scratch-root=", .make_absolute = true });
            run_cli_platforms_arm32.addArgs(&.{ "--suite", "platforms", "--filter", "test/int/", "--filter", "test/fx/", "--filter", "test/fx-open/" });
            run_cli_platforms_arm32.addArgs(&.{ b.fmt("--cross-target={s}", .{arm32_target}), "--cross-opt=dev" });
            if (run_args.len != 0) run_cli_platforms_arm32.addArgs(run_args);
            run_cli_platforms_arm32.addPassthruArgs();
            run_cli_platforms_arm32.step.dependOn(build_test_hosts_step);
            step.dependOn(&run_cli_platforms_arm32.step);
        }

        // The glue runtime cases with Zig, Rust and C hosts built for
        // arm32musl and apps built with the dev backend, under qemu.
        const run_cli_glue_arm32 = b.addRunArtifact(parallel_cli_runner_exe);
        run_cli_glue_arm32.addFileArg(fixture_roc);
        run_cli_glue_arm32.setCwd(test_fixtures.cachedRoot(&.{build_test_hosts_step}));
        run_cli_glue_arm32.addDirectoryArg2(test_fixtures.scratchDirectory(), .{ .prefix = "--scratch-root=", .make_absolute = true });
        run_cli_glue_arm32.addArgs(&.{ "--suite", "glue", "--glue-target", "arm32", "--filter", "glue runtime" });
        if (run_args.len != 0) run_cli_glue_arm32.addArgs(run_args);
        run_cli_glue_arm32.addPassthruArgs();
        run_cli_glue_arm32.step.dependOn(build_test_hosts_step);
        run_test_cli_glue_arm32_step.dependOn(&run_cli_glue_arm32.step);
    }

    // Add the compiled builtins module to roc exe and make it depend on the builtins being ready
    roc_exe.root_module.addImport("compiled_builtins", compiled_builtins_module);
    roc_exe.step.dependOn(&write_compiled_builtins.step);

    const llvm_embedded = addLlvmEmbeddedModule(b, roc_modules, if (host_only_flag) target else null);
    const llvm_embedded_files = llvm_embedded.files;
    const llvm_embedded_module = llvm_embedded.module;
    const full_llvm_private_runtimes = addLlvmPrivateRuntimesModule(b, roc_modules, null);
    const host_only_llvm_private_runtimes = addLlvmPrivateRuntimesModule(b, roc_modules, target);
    roc_exe.step.dependOn(&llvm_embedded_files.step);
    roc_exe.root_module.addImport("llvm_embedded", llvm_embedded_module);
    roc_exe.root_module.addImport("llvm_private_runtimes", if (host_only_flag) host_only_llvm_private_runtimes else full_llvm_private_runtimes);
    if (roc_debug_exe) |exe| {
        exe.step.dependOn(&llvm_embedded_files.step);
        exe.root_module.addImport("llvm_embedded", llvm_embedded_module);
        exe.root_module.addImport("llvm_private_runtimes", host_only_llvm_private_runtimes);
    }
    if (release_exe_for_llvm_embedded) |exe| {
        exe.step.dependOn(&llvm_embedded_files.step);
        exe.root_module.addImport("llvm_embedded", llvm_embedded_module);
        exe.root_module.addImport("llvm_private_runtimes", full_llvm_private_runtimes);
    }

    const llvm_compile_module = b.createModule(.{
        .root_source_file = b.path("src/llvm_compile/mod.zig"),
        .imports = &.{
            .{ .name = "base", .module = roc_modules.base },
            .{ .name = "collections", .module = roc_modules.collections },
            .{ .name = "layout", .module = roc_modules.layout },
            .{ .name = "backend", .module = roc_modules.backend },
            .{ .name = "lir", .module = roc_modules.lir },
            .{ .name = "llvm_codegen", .module = llvm_codegen_module },
            .{ .name = "vendor_llvm_compile_bindings", .module = roc_modules.vendor_llvm_compile_bindings },
            .{ .name = "build_options", .module = roc_modules.build_options },
            .{ .name = "roc_target", .module = roc_modules.roc_target },
            .{ .name = "builtins", .module = roc_modules.builtins },
            .{ .name = "llvm_embedded", .module = llvm_embedded_module },
            .{ .name = "embedded_lld", .module = roc_modules.embedded_lld },
        },
    });
    roc_modules.eval.addImport("llvm_compile", llvm_compile_module);
    roc_modules.glue.addImport("llvm_compile", llvm_compile_module);
    const llvm_support: LlvmSupport = .{
        .b = b,
        .target = target,
        .dependency_source = dependency_source,
        .llvm_codegen_module = llvm_codegen_module,
        .llvm_compile_module = llvm_compile_module,
        .zstd = zstd,
    };
    const roc_test_binaries: RocTestBinaries = .{
        .b = b,
        .target = target,
        .optimize = optimize,
        .test_filters = test_filters,
        .roc_modules = roc_modules,
        .compiled_builtins_module = compiled_builtins_module,
        .write_compiled_builtins = write_compiled_builtins,
        .flag_enable_tracy = flag_enable_tracy,
        .llvm_support = llvm_support,
    };

    // Add snapshot tool
    const snapshot_exe = b.addExecutable(.{
        .name = "snapshot",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/snapshot_tool/main.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
            .valgrind = valgrind_support,
        }),
    });
    snapshot_exe.root_module.addImport("shim_io", createShimIoModule(b));
    splitCompilerSections(snapshot_exe);
    configureBackend(snapshot_exe, target);
    roc_modules.addAll(snapshot_exe);
    snapshot_exe.root_module.addImport("compiled_builtins", compiled_builtins_module);
    snapshot_exe.step.dependOn(&write_compiled_builtins.step);
    llvm_support.add(snapshot_exe);

    add_tracy(b, roc_modules.build_options, snapshot_exe, target, true, flag_enable_tracy);
    const snapshot_exe_install = install_and_run(
        b,
        no_bin,
        snapshot_exe,
        null,
        build_snapshot_tool_step,
        run_snapshot_tool_step,
        run_args,
    );
    // Check-only benchmark: parse, canonicalize and type-check, nothing after.
    // Build it with -Doptimize=ReleaseFast to measure; it is never part of the
    // default install. `build-ci` builds it too, so it keeps compiling as the
    // checker's API changes even though nothing in CI runs it.
    const check_bench_exe = b.addExecutable(.{
        .name = "check_bench",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/check_bench/main.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
        }),
    });
    check_bench_exe.root_module.addImport("shim_io", createShimIoModule(b));
    configureBackend(check_bench_exe, target);
    check_bench_exe.root_module.addImport("base", roc_modules.base);
    check_bench_exe.root_module.addImport("parse", roc_modules.parse);
    check_bench_exe.root_module.addImport("can", roc_modules.can);
    check_bench_exe.root_module.addImport("check", roc_modules.check);
    check_bench_exe.root_module.addImport("compiled_builtins", compiled_builtins_module);
    check_bench_exe.step.dependOn(&write_compiled_builtins.step);
    add_tracy(b, roc_modules.build_options, check_bench_exe, target, false, flag_enable_tracy);
    const build_bench_check_step = b.step("build-bench-check", "Build the check-only benchmark (use -Doptimize=ReleaseFast)");
    build_bench_check_step.dependOn(&b.addInstallArtifact(check_bench_exe, .{}).step);
    build_ci_step.dependOn(build_bench_check_step);

    const check_snapshot_diff = CheckSnapshotDiffStep.create(b);
    check_snapshot_diff.step.dependOn(run_snapshot_tool_step);
    run_check_snapshots_step.dependOn(&check_snapshot_diff.step);

    // Add parallel eval test runner
    const simd_test_sources_module = b.createModule(.{
        .root_source_file = b.path("test/simd/eval_sources.zig"),
    });
    const eval_test_exe = b.addExecutable(.{
        .name = "eval-test-runner",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/eval/test/parallel_runner.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true, // needed for sljmp/setjmp
        }),
    });
    // The deepest eval test recurses ~1000 frames; Zig 0.16 codegen pushes that past
    // the 1 MiB Windows default. Reserve a generous stack so recursive eval tests
    // don't trip our SetUnhandledExceptionFilter stack-overflow handler.
    eval_test_exe.stack_size = stack_budget.roc_stack_size;
    configureBackend(eval_test_exe, target);
    roc_modules.addAll(eval_test_exe);
    eval_test_exe.root_module.addOptions("coverage_options", blk: {
        const opts = b.addOptions();
        opts.addOption(bool, "coverage", false);
        break :blk opts;
    });
    eval_test_exe.root_module.addImport("compiled_builtins", compiled_builtins_module);
    eval_test_exe.root_module.addImport("bytebox", bytebox.module("bytebox"));
    eval_test_exe.root_module.addImport("test_harness", createTestHarnessModule(b, roc_modules));
    eval_test_exe.root_module.addImport("simd_test_sources", simd_test_sources_module);
    eval_test_exe.root_module.addImport("shim_io", createShimIoModule(b));
    eval_test_exe.step.dependOn(&write_compiled_builtins.step);
    llvm_support.add(eval_test_exe);
    add_tracy(b, roc_modules.build_options, eval_test_exe, target, true, flag_enable_tracy);
    // Build eval runner args: forward all --test-filter values as --filter args.
    const eval_run_args = if (test_filters.len > 0) blk: {
        var eval_args_list = std.ArrayList([]const u8).empty;
        for (run_args) |arg| {
            eval_args_list.append(b.allocator, arg) catch @panic("OOM");
        }
        for (test_filters) |f| {
            eval_args_list.append(b.allocator, "--filter") catch @panic("OOM");
            eval_args_list.append(b.allocator, f) catch @panic("OOM");
        }
        break :blk eval_args_list.toOwnedSlice(b.allocator) catch @panic("OOM");
    } else run_args;
    _ = install_and_run(
        b,
        no_bin,
        eval_test_exe,
        null,
        build_test_eval_runner_step,
        run_test_eval_step,
        eval_run_args,
    );

    // The eval corpus on a 32-bit host, where compile-time evaluation runs
    // native arm32 code. Only a runner built for arm32 Linux runs under qemu,
    // so these steps need a configuration that builds one (see
    // `arm32_eval_jobs` in src/build/minici.zig). `run-test-eval-arm32-<k>`
    // runs part k of the corpus (see src/build/arm32_eval.zig).
    const runs_arm32_eval = target.result.cpu.arch == .arm and target.result.os.tag == .linux;
    inline for (0..arm32_eval.parts + 1) |part| {
        const step = if (part == 0)
            run_test_eval_arm32_step
        else
            b.step(arm32_eval.part_steps[part - 1], std.fmt.comptimePrint("Run part {d} of {d} of the eval corpus under qemu-arm-static (see run-test-eval-arm32)", .{ part, arm32_eval.parts }));
        if (!runs_arm32_eval) {
            step.dependOn(&b.addFail("the arm32 eval steps run the eval runner built for arm32 Linux: configure the build with -Dtarget=arm-linux-musleabihf -Dcpu=generic+v7a+vfp3+neon").step);
        } else if (!no_bin) {
            const run_eval_arm32 = addArm32Run(b, eval_test_exe);
            if (part != 0) run_eval_arm32.addArgs(&.{ "--partition", std.fmt.comptimePrint("{d}/{d}", .{ part, arm32_eval.parts }) });
            if (eval_run_args.len != 0) run_eval_arm32.addArgs(eval_run_args);
            run_eval_arm32.addPassthruArgs();
            run_eval_arm32.has_side_effects = true;
            step.dependOn(&run_eval_arm32.step);
        }
    }

    // `run-test-eval` leaves LLVM evaluation out for speed. This focused run
    // keeps the exact-bit float contract gated on every pull request, so
    // backend drift does not wait for the nightly suite.
    const run_llvm_float_bits_eval = b.addRunArtifact(eval_test_exe);
    run_llvm_float_bits_eval.addArgs(&.{
        "--llvm",
        "--threads",
        "1",
        "--filter",
        "exact bits agree across backends",
    });
    run_llvm_float_bits_eval.addPassthruArgs();
    run_llvm_float_bits_eval.step.dependOn(build_test_eval_runner_step);
    run_test_eval_llvm_float_bits_step.dependOn(&run_llvm_float_bits_eval.step);

    const run_simd_eval = b.addRunArtifact(eval_test_exe);
    run_simd_eval.addArgs(&.{
        "--filter",
        "SIMD full differential corpus",
        "--threads",
        "1",
        "--timeout",
        "900000",
        "--llvm",
    });

    const eval_host_effects_exe = b.addExecutable(.{
        .name = "eval-host-effects-runner",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/eval/test/host_effects_runner.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
        }),
    });
    eval_host_effects_exe.root_module.addImport("shim_io", createShimIoModule(b));
    configureBackend(eval_host_effects_exe, target);
    roc_modules.addAll(eval_host_effects_exe);
    eval_host_effects_exe.root_module.addImport("builtins", roc_modules.builtins);
    eval_host_effects_exe.root_module.addImport("compiled_builtins", compiled_builtins_module);
    eval_host_effects_exe.root_module.addImport("bytebox", bytebox.module("bytebox"));
    eval_host_effects_exe.root_module.addImport("test_harness", createTestHarnessModule(b, roc_modules));
    eval_host_effects_exe.step.dependOn(&write_compiled_builtins.step);
    llvm_support.add(eval_host_effects_exe);
    const eval_host_effects_run_args = if (test_filters.len > 0) blk: {
        var eval_args_list = std.ArrayList([]const u8).empty;
        for (run_args) |arg| {
            eval_args_list.append(b.allocator, arg) catch @panic("OOM");
        }
        for (test_filters) |f| {
            eval_args_list.append(b.allocator, "--filter") catch @panic("OOM");
            eval_args_list.append(b.allocator, f) catch @panic("OOM");
        }
        break :blk eval_args_list.toOwnedSlice(b.allocator) catch @panic("OOM");
    } else run_args;
    _ = install_and_run(
        b,
        no_bin,
        eval_host_effects_exe,
        null,
        build_test_eval_host_effects_runner_step,
        run_test_eval_host_effects_step,
        eval_host_effects_run_args,
    );

    const strategy_differential_exe = b.addExecutable(.{
        .name = "strategy-differential-runner",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/eval/test/strategy_differential_runner.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
        }),
    });
    strategy_differential_exe.root_module.addImport("shim_io", createShimIoModule(b));
    strategy_differential_exe.stack_size = stack_budget.roc_stack_size;
    configureBackend(strategy_differential_exe, target);
    roc_modules.addAll(strategy_differential_exe);
    strategy_differential_exe.root_module.addImport("builtins", roc_modules.builtins);
    strategy_differential_exe.root_module.addImport("compiled_builtins", compiled_builtins_module);
    strategy_differential_exe.root_module.addImport("bytebox", bytebox.module("bytebox"));
    strategy_differential_exe.root_module.addImport("test_harness", createTestHarnessModule(b, roc_modules));
    strategy_differential_exe.root_module.addImport("simd_test_sources", simd_test_sources_module);
    strategy_differential_exe.step.dependOn(&write_compiled_builtins.step);
    llvm_support.add(strategy_differential_exe);
    _ = install_and_run(
        b,
        no_bin,
        strategy_differential_exe,
        null,
        build_test_strategy_differential_runner_step,
        run_test_strategy_differential_step,
        eval_host_effects_run_args,
    );

    // One explicitly expensive proof gate owns every execution lane. Keep the
    // commands sequential: each corpus is intentionally large, and running
    // several compiler instances concurrently obscures failures and wastes RAM.
    const run_simd_runtime_dev = b.addRunArtifact(roc_exe);
    run_simd_runtime_dev.setCwd(test_fixtures.cachedRoot(&.{build_test_hosts_step}));
    run_simd_runtime_dev.addArgs(&.{ "--opt=dev", "--no-cache", "test/simd/differential.roc" });
    run_simd_runtime_dev.step.dependOn(build_test_hosts_step);

    // The host architecture's `v1` target is a consumer of its own: its dev
    // backend lowers every op whose default instructions sit above the
    // baseline through different sequences.
    const run_simd_runtime_v1_dev = b.addSystemCommand(&.{ "bash", "ci/run_simd_v1_differential.sh" });
    run_simd_runtime_v1_dev.addFileArg(fixture_roc);
    run_simd_runtime_v1_dev.setCwd(test_fixtures.cachedRoot(&.{build_test_hosts_step}));
    run_simd_runtime_v1_dev.step.dependOn(&run_simd_runtime_dev.step);

    const run_simd_runtime_speed = b.addRunArtifact(roc_exe);
    run_simd_runtime_speed.setCwd(test_fixtures.cachedRoot(&.{build_test_hosts_step}));
    run_simd_runtime_speed.addArgs(&.{ "--opt=speed", "--no-cache", "test/simd/differential.roc" });
    run_simd_runtime_speed.step.dependOn(&run_simd_runtime_v1_dev.step);

    const run_simd_ctfe = b.addRunArtifact(roc_exe);
    run_simd_ctfe.setCwd(test_fixtures.cachedRoot(&.{build_test_hosts_step}));
    run_simd_ctfe.addArgs(&.{ "test", "--opt=speed", "--no-cache", "test/simd/differential.roc" });
    run_simd_ctfe.step.dependOn(&run_simd_runtime_speed.step);

    run_simd_eval.step.dependOn(&run_simd_ctfe.step);

    run_test_simd_differential_step.dependOn(&run_simd_eval.step);

    const wasm_archive_exe = b.addExecutable(.{
        .name = "wasm_archive",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/wasm_archive.zig"),
            .target = hostToolTarget(b, optimize),
            .optimize = optimize,
        }),
    });
    configureBackend(wasm_archive_exe, b.graph.host);
    wasm_archive_exe.root_module.addImport("bundle", roc_modules.bundleWithZstd(b, host_zstd));
    wasm_archive_exe.root_module.addImport("build_options", roc_modules.build_options);

    // The playground Wasm module compiles the whole compiler for wasm32, which
    // makes it the most expensive job in `build-ci`. Measured peak linker RSS
    // for the same sources: Debug 11.8 GiB (85 MB of output), ReleaseSafe
    // 9.6 GiB, ReleaseSmall 4.0 GiB. The default build does not need a Debug
    // Wasm module -- the playground is driven over a Wasm protocol rather than
    // a debugger, and the compiler code it contains is safety-checked by the
    // native Debug tests -- so an unrequested Debug default becomes
    // ReleaseSmall. That also makes the default build agree with CI, which runs
    // `run-test-playground -Doptimize=ReleaseSmall`, and with `repl_wasm` and
    // `echo`, which are pinned to ReleaseSmall for the same reason.
    //
    // Every explicitly requested mode is honored, including `-Doptimize=Debug`:
    // an omitted `-Doptimize` also resolves to `.debug`, so the two are only
    // distinguishable through `user_input_options` (as with `target` and `cpu`
    // above). Asking for a Debug playground has to keep working -- it is just
    // not what an unqualified `zig build` should spend 12 GiB on.
    const playground_wasm_optimize: std.builtin.OptimizeMode =
        if (optimize == .debug and !b.user_input_options.contains("optimize"))
            .small
        else
            optimize;

    const playground_exe = b.addExecutable(.{
        .name = "playground",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/playground_wasm/main.zig"),
            .target = b.resolveTargetQuery(.{
                .cpu_arch = .wasm32,
                .os_tag = .freestanding,
            }),
            .optimize = playground_wasm_optimize,
        }),
    });
    playground_exe.root_module.addImport("shim_io", createShimIoModule(b));
    configureBackend(playground_exe, b.resolveTargetQuery(.{
        .cpu_arch = .wasm32,
        .os_tag = .freestanding,
    }));
    playground_exe.entry = .disabled;
    playground_exe.rdynamic = true;
    playground_exe.link_function_sections = true;
    playground_exe.import_memory = false;
    roc_modules.addAll(playground_exe);
    playground_exe.root_module.addImport("compiler_version", compiler_version_module);
    playground_exe.root_module.addImport("compiled_builtins", compiled_builtins_module);
    playground_exe.step.dependOn(&write_compiled_builtins.step);

    add_tracy(b, roc_modules.build_options, playground_exe, b.resolveTargetQuery(.{
        .cpu_arch = .wasm32,
        .os_tag = .freestanding,
    }), false, null);

    const playground_install = b.addInstallArtifact(playground_exe, .{});
    build_playground_step.dependOn(&playground_install.step);

    const playground_wasm_archive_cmd = b.addRunArtifact(wasm_archive_exe);
    playground_wasm_archive_cmd.addFileArg(playground_exe.getEmittedBin());
    const playground_wasm_archive_out = playground_wasm_archive_cmd.addOutputFileArg("playground.wasm.zst");
    const playground_wasm_archive_install = b.addInstallFileWithDir(playground_wasm_archive_out, .lib, "playground/playground.wasm.zst");
    build_playground_wasm_archive_step.dependOn(&playground_wasm_archive_install.step);

    const repl_wasm_target = b.resolveTargetQuery(.{
        .cpu_arch = .wasm32,
        .os_tag = .freestanding,
    });
    const repl_wasm = b.addExecutable(.{
        .name = "repl",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/repl_wasm/main.zig"),
            .target = repl_wasm_target,
            .optimize = .small,
        }),
    });
    repl_wasm.root_module.addImport("shim_io", createShimIoModule(b));
    configureBackend(repl_wasm, repl_wasm_target);
    repl_wasm.entry = .disabled;
    repl_wasm.rdynamic = true;
    repl_wasm.link_function_sections = true;
    repl_wasm.import_memory = false;
    roc_modules.addAll(repl_wasm);
    repl_wasm.root_module.addImport("ReplSession.zig", b.createModule(.{
        .root_source_file = b.path("src/cli/ReplSession.zig"),
        .target = repl_wasm_target,
        .optimize = .small,
        .imports = &.{
            .{ .name = "base", .module = roc_modules.base },
            .{ .name = "can", .module = roc_modules.can },
            .{ .name = "check", .module = roc_modules.check },
            .{ .name = "compile", .module = roc_modules.compile },
            .{ .name = "ctx", .module = roc_modules.ctx },
            .{ .name = "eval", .module = roc_modules.eval },
            .{ .name = "lir", .module = roc_modules.lir },
            .{ .name = "parse", .module = roc_modules.parse },
            .{ .name = "reporting", .module = roc_modules.reporting },
        },
    }));
    repl_wasm.root_module.addImport("compiled_builtins", compiled_builtins_module);
    repl_wasm.step.dependOn(&write_compiled_builtins.step);
    add_tracy(b, roc_modules.build_options, repl_wasm, repl_wasm_target, false, null);

    const repl_wasm_install = b.addInstallFile(repl_wasm.getEmittedBin(), "lib/repl/repl.wasm");
    build_repl_wasm_step.dependOn(&repl_wasm_install.step);

    const repl_wasm_archive_cmd = b.addRunArtifact(wasm_archive_exe);
    repl_wasm_archive_cmd.addFileArg(repl_wasm.getEmittedBin());
    const repl_wasm_archive_out = repl_wasm_archive_cmd.addOutputFileArg("repl.wasm.zst");
    const repl_wasm_archive_install = b.addInstallFileWithDir(repl_wasm_archive_out, .lib, "repl/repl.wasm.zst");
    build_repl_wasm_archive_step.dependOn(&repl_wasm_archive_install.step);
    inline for (.{ "index.html", "app.js", "cells.js", "worker.js" }) |filename| {
        const install_file = b.addInstallFile(b.path("src/repl_wasm/www/" ++ filename), "lib/repl/" ++ filename);
        build_repl_wasm_step.dependOn(&install_file.step);
        build_web_step.dependOn(&install_file.step);
    }
    const repl_protocol_types = b.addInstallFile(b.path("src/repl_wasm/protocol.d.ts"), "lib/repl/protocol.d.ts");
    build_repl_wasm_step.dependOn(&repl_protocol_types.step);
    build_web_step.dependOn(&repl_protocol_types.step);

    const repl_wasm_test = b.addExecutable(.{
        .name = "repl_wasm_test",
        .root_module = b.createModule(.{
            .root_source_file = b.path("test/repl-wasm-test/main.zig"),
            .target = target,
            .optimize = optimize,
        }),
    });
    repl_wasm_test.root_module.addImport("shim_io", createShimIoModule(b));
    configureBackend(repl_wasm_test, target);
    repl_wasm_test.root_module.addImport("bytebox", bytebox.module("bytebox"));
    repl_wasm_test.root_module.addImport("build_options", roc_modules.build_options);
    build_test_repl_wasm_runner_step.dependOn(&repl_wasm_test.step);
    const run_repl_wasm_test = b.addRunArtifact(repl_wasm_test);
    run_repl_wasm_test.addFileArg(repl_wasm.getEmittedBin());
    run_repl_wasm_test.step.dependOn(&repl_wasm.step);
    run_test_repl_wasm_step.dependOn(&run_repl_wasm_test.step);
    const run_repl_cells_test = b.addSystemCommand(&.{ "node", "--test" });
    run_repl_cells_test.addFileArg(b.path("test/repl-wasm-test/cells.test.mjs"));
    run_test_repl_wasm_step.dependOn(&run_repl_cells_test.step);

    // Build echo.wasm—echo platform compiled to wasm32-freestanding.
    // Also serves as a regression test that the compile module stays wasm-compatible.
    {
        const echo_wasm_target = b.resolveTargetQuery(.{ .cpu_arch = .wasm32, .os_tag = .freestanding });
        const echo_wasm = b.addExecutable(.{
            .name = "echo",
            .root_module = b.createModule(.{
                .root_source_file = b.path("src/echo_platform/echo.zig"),
                .target = echo_wasm_target,
                .optimize = .small,
            }),
        });
        echo_wasm.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(echo_wasm, echo_wasm_target);
        // This embeds the recursive compiler and interpreter, so its linear-memory
        // stack needs the compiler budget rather than wasm's 1 MiB default.
        echo_wasm.stack_size = stack_budget.roc_stack_size;
        echo_wasm.entry = .disabled;
        echo_wasm.rdynamic = true;
        echo_wasm.root_module.addImport("compile", roc_modules.compile);
        echo_wasm.root_module.addImport("check", roc_modules.check);
        echo_wasm.root_module.addImport("eval", roc_modules.eval);
        echo_wasm.root_module.addImport("lir", roc_modules.lir);
        echo_wasm.root_module.addImport("layout", roc_modules.layout);
        echo_wasm.root_module.addImport("base", roc_modules.base);
        echo_wasm.root_module.addImport("can", roc_modules.can);
        echo_wasm.root_module.addImport("echo_platform", roc_modules.echo_platform);
        echo_wasm.root_module.addImport("reporting", roc_modules.reporting);
        echo_wasm.root_module.addImport("roc_target", roc_modules.roc_target);
        echo_wasm.root_module.addImport("compiled_builtins", compiled_builtins_module);
        echo_wasm.root_module.addImport(
            "compressed_builtins",
            addCompressedBuiltins(b, wasm_archive_exe, builtin_compiler, b.path(builtin_roc_path)),
        );
        echo_wasm.root_module.addImport("WasmFilesystem.zig", b.createModule(.{
            .root_source_file = b.path("src/playground_wasm/WasmFilesystem.zig"),
            .target = echo_wasm_target,
            .imports = &.{.{ .name = "ctx", .module = roc_modules.ctx }},
        }));
        echo_wasm.step.dependOn(&write_compiled_builtins.step);

        const echo_wasm_install = b.addInstallFile(echo_wasm.getEmittedBin(), "lib/echo/echo.wasm");
        echo_wasm_step.dependOn(&echo_wasm_install.step);

        const echo_wasm_archive_cmd = b.addRunArtifact(wasm_archive_exe);
        echo_wasm_archive_cmd.addFileArg(echo_wasm.getEmittedBin());
        const echo_wasm_archive_out = echo_wasm_archive_cmd.addOutputFileArg("echo.wasm.zst");
        const echo_wasm_archive_install = b.addInstallFileWithDir(echo_wasm_archive_out, .lib, "echo/echo.wasm.zst");
        echo_wasm_archive_step.dependOn(&echo_wasm_archive_install.step);

        const check_echo_wasm_size = CheckWasmSizeStep.create(b, echo_wasm, echo_wasm_size_budget, "echo_wasm_size_budget");
        check_echo_wasm_size_step.dependOn(&check_echo_wasm_size.step);

        // Copy the echo platform www files alongside echo.wasm
        inline for (.{ "index.html", "app.js" }) |filename| {
            const install_file = b.addInstallFile(b.path("src/echo_platform/www/" ++ filename), "lib/echo/" ++ filename);
            echo_wasm_step.dependOn(&install_file.step);
        }

        // echo_native: native binary that drives the same runEcho pipeline as
        // echo.wasm. Use it to debug compile/run failures with real stack
        // traces. `zig build run-echo -- path/to/app.roc [--with-file Name=path] ...`
        const echo_native_exe = b.addExecutable(.{
            .name = "echo_native",
            .root_module = b.createModule(.{
                .root_source_file = b.path("src/echo_platform/echo_native.zig"),
                .target = target,
                .optimize = optimize,
                // CoreCtx.default's OS vtable pulls in std.c.getenv (and
                // transitively std.net's getaddrinfo); Zig 0.16 requires
                // libc to be linked explicitly when std.c.* is referenced.
                .link_libc = true,
            }),
        });
        echo_native_exe.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(echo_native_exe, target);
        echo_native_exe.root_module.linkLibrary(zstd.artifact("zstd"));
        echo_native_exe.root_module.addImport("build_options", roc_modules.build_options);
        echo_native_exe.root_module.addImport("compile", roc_modules.compile);
        echo_native_exe.root_module.addImport("check", roc_modules.check);
        echo_native_exe.root_module.addImport("eval", roc_modules.eval);
        echo_native_exe.root_module.addImport("lir", roc_modules.lir);
        echo_native_exe.root_module.addImport("layout", roc_modules.layout);
        echo_native_exe.root_module.addImport("base", roc_modules.base);
        echo_native_exe.root_module.addImport("can", roc_modules.can);
        echo_native_exe.root_module.addImport("echo_platform", roc_modules.echo_platform);
        echo_native_exe.root_module.addImport("reporting", roc_modules.reporting);
        echo_native_exe.root_module.addImport("roc_target", roc_modules.roc_target);
        echo_native_exe.root_module.addImport("compiled_builtins", compiled_builtins_module);
        echo_native_exe.step.dependOn(&write_compiled_builtins.step);

        const echo_native_install = b.addInstallArtifact(echo_native_exe, .{});

        const run_echo_step = b.step("run-echo", "Run the native echo platform driver (debug helper for echo.wasm)");
        const run_echo_cmd = b.addRunArtifact(echo_native_exe);
        if (run_args.len != 0) run_echo_cmd.addArgs(run_args);
        run_echo_cmd.addPassthruArgs();
        run_echo_cmd.step.dependOn(&echo_native_install.step);
        run_echo_step.dependOn(&run_echo_cmd.step);

        // test-echo-native: runs echo programs through the native driver,
        // which reads the synthetic app and the embedded platform from its
        // virtual tree while every other path reaches the host filesystem.
        build_test_echo_native_runner_step.dependOn(&echo_native_exe.step);
        const EchoNativeCase = struct {
            app: []const u8,
            with_files: []const [2][]const u8 = &.{},
            stdout: []const u8,
        };
        const echo_native_cases = [_]EchoNativeCase{
            .{ .app = "test/echo/alias_of_function_field.roc", .stdout = "ok" },
            .{
                .app = "test/echo/issue_12189_imported_generic_tuple_nominal.roc",
                .with_files = &.{.{ "Issue12189Mod", "test/echo/Issue12189Mod.roc" }},
                .stdout = "15\n",
            },
            .{
                .app = "test/echo/imported_generic_nominal_reads.roc",
                .with_files = &.{.{ "ImportedGenericNominals", "test/echo/ImportedGenericNominals.roc" }},
                .stdout = "field: 2\ndestructured: 1\nannotated: 3\nconcrete export: 3\nnested path: 6\ntag payload: 7\nlocal nested path: 9\n",
            },
        };
        for (echo_native_cases) |case| {
            const run_case = b.addRunArtifact(echo_native_exe);
            run_case.setName(b.fmt("echo_native {s}", .{case.app}));
            run_case.addFileArg(b.path(case.app));
            for (case.with_files) |with_file| {
                run_case.addArg("--with-file");
                run_case.addPrefixedFileArg(b.fmt("{s}=", .{with_file[0]}), b.path(with_file[1]));
            }
            run_case.expectStdOutEqual(case.stdout);
            run_case.expectExitCode(0);
            run_test_echo_native_step.dependOn(&run_case.step);
        }

        // test-echo-wasm: bytebox-driven integration test that loads the
        // declared echo.wasm artifact, supplies in-process js_echo + js_stderr,
        // and asserts the tutorial example produces the expected output.
        const echo_wasm_test_exe = b.addExecutable(.{
            .name = "echo_wasm_test",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/echo-wasm-test/main.zig"),
                .target = target,
                .optimize = optimize,
            }),
        });
        echo_wasm_test_exe.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(echo_wasm_test_exe, target);
        echo_wasm_test_exe.root_module.addImport("bytebox", bytebox.module("bytebox"));
        echo_wasm_test_exe.root_module.addImport("build_options", roc_modules.build_options);
        build_test_echo_wasm_runner_step.dependOn(&echo_wasm_test_exe.step);

        const run_test_echo_wasm_step = b.step("run-test-echo-wasm", "Run echo.wasm tutorial example through bytebox");
        const run_echo_wasm_test = b.addRunArtifact(echo_wasm_test_exe);
        run_echo_wasm_test.addFileArg(echo_wasm.getEmittedBin());
        run_test_echo_wasm_step.dependOn(&run_echo_wasm_test.step);
    }

    build_web_step.dependOn(&playground_install.step);
    build_web_step.dependOn(&repl_wasm_install.step);
    build_web_step.dependOn(echo_wasm_step);

    {
        const glue_release_exe = b.addExecutable(.{
            .name = "glue_release",
            .root_module = b.createModule(.{
                .root_source_file = b.path("src/build/glue_release.zig"),
                .target = target,
                .optimize = optimize,
            }),
        });
        glue_release_exe.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(glue_release_exe, target);
        glue_release_exe.root_module.addImport("build_options", roc_modules.build_options);

        const glue_release_cmd = b.addRunArtifact(glue_release_exe);
        glue_release_cmd.addArg(glue_release_tag orelse "nightly-local");
        const glue_release_dir = glue_release_cmd.addOutputDirectoryArg("glue-release");

        const glue_release_install = b.addInstallDirectory(.{
            .source_dir = glue_release_dir,
            .install_dir = .prefix,
            .install_subdir = "glue-release",
        });
        const clean_glue_release_install = buildChecksRun(b, "remove-dir-tree");
        clean_glue_release_install.addDirectoryArg(.{ .relative = .{ .base = .install_prefix, .sub_path = "glue-release" } });
        glue_release_install.step.dependOn(&clean_glue_release_install.step);
        build_glue_release_step.dependOn(&glue_release_install.step);
    }

    // Build playground integration tests - now enabled for all optimization modes.
    // These drive `playground_exe` itself rather than a private copy of the same
    // root source: a second full compiler-for-wasm32 build would be duplicated
    // work, and testing the module `build-web` actually ships is the point.
    const playground_test_install = blk: {
        // The native runner follows `optimize` like every other test runner.
        // It used to share the Wasm copy's optimize mode so that the two agreed
        // on `compiler_version`; that expectation is now passed in explicitly
        // below, so the runner is free to keep Debug's safety checks.
        const playground_integration_test_exe = b.addExecutable(.{
            .name = "playground_integration_test",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/playground-integration/main.zig"),
                .target = target,
                .optimize = optimize,
            }),
        });
        playground_integration_test_exe.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(playground_integration_test_exe, target);
        playground_integration_test_exe.root_module.addImport("compiler_version", compiler_version_module);
        playground_integration_test_exe.root_module.addImport("bytebox", bytebox.module("bytebox"));
        playground_integration_test_exe.root_module.addImport("build_options", roc_modules.build_options);
        playground_integration_test_exe.root_module.addImport("test_harness", createTestHarnessModule(b, roc_modules));
        roc_modules.addAll(playground_integration_test_exe);

        const install = b.addInstallArtifact(playground_integration_test_exe, .{});
        install.step.dependOn(&playground_exe.step);
        build_test_playground_runner_step.dependOn(&install.step);

        const run_playground_test = b.addRunArtifact(playground_integration_test_exe);
        run_playground_test.addArg("--wasm-path");
        run_playground_test.addFileArg(playground_exe.getEmittedBin());
        // The runner cannot read the playground's version off its own
        // build_options: that prefix comes from the runner's own build mode, and
        // the two binaries are built at different optimize levels.
        run_playground_test.addArg("--playground-version");
        run_playground_test.addArg(compiler_version_override orelse
            compilerVersionForMode(b, playground_wasm_optimize, compiler_version_git));
        for (test_filters) |f| {
            run_playground_test.addArg("--filter");
            run_playground_test.addArg(f);
        }
        if (run_args.len != 0) run_playground_test.addArgs(run_args);
        run_playground_test.addPassthruArgs();
        run_playground_test.step.dependOn(&install.step);
        run_test_playground_step.dependOn(&run_playground_test.step);

        break :blk install;
    };

    // Add serialization size check
    // This verifies that Serialized types have the same size on 32-bit and 64-bit platforms
    // using compile-time assertions
    {
        // Build for native - will fail at compile time if sizes don't match expected
        const size_check_native = b.addExecutable(.{
            .name = "serialization_size_check_native",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/serialization_size_check.zig"),
                .target = target,
                .optimize = .debug,
            }),
        });
        size_check_native.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(size_check_native, target);
        roc_modules.addAll(size_check_native);

        // Build for wasm32 (32-bit) - will fail at compile time if sizes don't match expected
        const size_check_wasm32 = b.addExecutable(.{
            .name = "serialization_size_check_wasm32",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/serialization_size_check.zig"),
                .target = b.resolveTargetQuery(.{
                    .cpu_arch = .wasm32,
                    .os_tag = .freestanding,
                }),
                .optimize = .debug,
            }),
        });
        size_check_wasm32.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(size_check_wasm32, b.resolveTargetQuery(.{
            .cpu_arch = .wasm32,
            .os_tag = .freestanding,
        }));
        size_check_wasm32.entry = .disabled;
        size_check_wasm32.rdynamic = true;
        roc_modules.addAll(size_check_wasm32);

        // Run the native version to confirm (wasm32 build is enough to verify 32-bit)
        const run_native = b.addRunArtifact(size_check_native);

        // The test passes if both executables build successfully (compile-time checks pass)
        // and the native one runs without error
        build_test_serialization_sizes_step.dependOn(&size_check_native.step);
        build_test_serialization_sizes_step.dependOn(&size_check_wasm32.step);
        run_test_serialization_sizes_step.dependOn(build_test_serialization_sizes_step);
        run_test_serialization_sizes_step.dependOn(&run_native.step);
    }

    // Build WASM static library fixture and test runner with bytebox.
    {
        const provided_callable_wasm_host = b.addObject(.{
            .name = "provided_callable_wasm_host",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/provided-callable-host/platform/wasm_host.zig"),
                .target = wasm32_resolved_target,
                .optimize = optimize,
                .strip = strip,
                .omit_frame_pointer = omit_frame_pointer,
                .pic = true,
            }),
        });
        configureBackend(provided_callable_wasm_host, wasm32_resolved_target);
        provided_callable_wasm_host.root_module.addImport("builtins", roc_modules.builtins);
        provided_callable_wasm_host.root_module.addImport("host_alloc", roc_modules.host_alloc);
        provided_callable_wasm_host.link_function_sections = true;
        provided_callable_wasm_host.link_data_sections = true;

        // Each app tree is staged with its platform's Roc modules and wasm
        // host, so every input a `roc build` below reads is a hashed input of
        // its cached step, and the built modules are declared outputs.
        const provided_callable_app_sources = b.addWriteFiles();
        _ = provided_callable_app_sources.addCopyDirectory(b.path("test/provided-callable-host"), ".", .{
            .include_extensions = &.{".roc"},
        });
        _ = provided_callable_app_sources.addCopyFile(provided_callable_wasm_host.getEmittedBin(), "platform/targets/wasm32/host.wasm");

        const wasm_app_sources = b.addWriteFiles();
        _ = wasm_app_sources.addCopyDirectory(b.path("test/wasm"), ".", .{
            .include_extensions = &.{".roc"},
        });
        _ = wasm_app_sources.addCopyFile(test_fixtures.output(wasm_host_step, "test/wasm/platform/targets/wasm32/host.wasm"), "platform/targets/wasm32/host.wasm");
        _ = wasm_app_sources.addCopyFile(test_fixtures.output(test_platform_hosts.wasm32v1, "test/wasm/platform/targets/wasm32v1/host.wasm"), "platform/targets/wasm32v1/host.wasm");
        _ = wasm_app_sources.addCopyFile(test_fixtures.output(wasm_host_step, "test/wasm/platform/targets/wasm32/host.wasm"), "static-lib-platform/targets/wasm32/host.wasm");
        _ = wasm_app_sources.addCopyFile(test_fixtures.output(test_platform_hosts.wasm32v1, "test/wasm/platform/targets/wasm32v1/host.wasm"), "static-lib-platform/targets/wasm32v1/host.wasm");
        _ = wasm_app_sources.addCopyFile(test_fixtures.output(wasm_host_step, "test/wasm/platform/targets/wasm32/host.wasm"), "reserved-low-memory-platform/targets/wasm32/host.wasm");
        _ = wasm_app_sources.addCopyFile(test_fixtures.output(test_platform_hosts.wasm32v1, "test/wasm/platform/targets/wasm32v1/host.wasm"), "reserved-low-memory-platform/targets/wasm32v1/host.wasm");
        wasm_app_sources.step.dependOn(wasm_host_step);

        const build_wasm_provided_callable_app = addWasmStaticLibAppBuild(b, roc_exe, build_roc_step, build_test_hosts_step, provided_callable_app_sources, "app.roc", &.{}, "app.wasm", "wasm32");
        build_test_wasm_static_lib_runner_step.dependOn(&build_wasm_provided_callable_app.run.step);

        const build_wasm_app = addWasmStaticLibAppBuild(b, roc_exe, build_roc_step, build_test_hosts_step, wasm_app_sources, "app.roc", &.{}, "app.wasm", "wasm32");
        build_test_wasm_static_lib_runner_step.dependOn(&build_wasm_app.run.step);

        var wasm_static_lib_cart_outputs: [wasm_static_lib_carts.len]std.Build.LazyPath = undefined;
        for (wasm_static_lib_carts, &wasm_static_lib_cart_outputs) |cart, *output| {
            const built = addWasmStaticLibAppBuild(b, roc_exe, build_roc_step, build_test_hosts_step, wasm_app_sources, cart.app, cart.options, cart.output, cart.target);
            if (cart.split_bytes) |split_bytes| built.run.setEnvironmentVariable("ROC_WASM_SPLIT_BYTES", split_bytes);
            build_test_wasm_static_lib_runner_step.dependOn(&built.run.step);
            output.* = built.output;
        }

        const wasm_test_exe = b.addExecutable(.{
            .name = "wasm_static_lib_test",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/wasm/main.zig"),
                .target = target,
                .optimize = optimize,
            }),
        });
        wasm_test_exe.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(wasm_test_exe, target);
        wasm_test_exe.root_module.addImport("bytebox", bytebox.module("bytebox"));
        wasm_test_exe.root_module.addImport("build_options", roc_modules.build_options);
        wasm_test_exe.root_module.addImport("shim_symbols", roc_modules.shim_symbols);

        if (b.option([]const u8, "wasm-cart", "Run one wasm static-library cart, selected by its output filename")) |selected| {
            const index = for (wasm_static_lib_carts, 0..) |cart, i| {
                if (std.mem.eql(u8, cart.output, selected)) break i;
            } else std.debug.panic("Unknown wasm cart output: {s}", .{selected});
            const cart = wasm_static_lib_carts[index];
            const args = cart.run_args orelse std.debug.panic("Wasm cart has no runtime assertion: {s}", .{selected});
            const run_cart = b.addRunArtifact(wasm_test_exe);
            run_cart.addArg("--wasm-path");
            run_cart.addFileArg(wasm_static_lib_cart_outputs[index]);
            run_cart.addArgs(args);
            b.step("run-test-wasm-cart", "Build and run only the selected wasm static-library cart").dependOn(&run_cart.step);
        }

        const install = b.addInstallArtifact(wasm_test_exe, .{});
        build_test_wasm_static_lib_runner_step.dependOn(&install.step);

        const wasm_dce_check_exe = b.addExecutable(.{
            .name = "wasm_dce_check",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/archive/archive_check.zig"),
                .target = target,
                .optimize = optimize,
            }),
        });
        wasm_dce_check_exe.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(wasm_dce_check_exe, target);
        build_test_wasm_static_lib_runner_step.dependOn(&wasm_dce_check_exe.step);
        const run_wasm_dce_check = b.addRunArtifact(wasm_dce_check_exe);
        run_wasm_dce_check.addFileArg(build_wasm_app.output);
        run_wasm_dce_check.addArgs(&.{
            "--absent",
            "roc_unused_host_canary_7f3a9c",
            "--absent",
            "roc_dead_private_helper_canary_41d2cb",
            "--absent",
            "ROC_DCE_WASM_DEAD_HOSTED_BLOB_0ac91d",
            "--absent",
            "ROC_DCE_WASM_DEAD_HELPER_BLOB_f25a77",
            "ROC_DCE_WASM_SHARED_BLOB_31e82f",
        });
        run_test_wasm_static_lib_step.dependOn(&run_wasm_dce_check.step);

        const run_wasm_test = b.addRunArtifact(wasm_test_exe);
        run_wasm_test.addArg("--wasm-path");
        run_wasm_test.addFileArg(build_wasm_app.output);
        run_wasm_test.addPassthruArgs();
        if (run_args.len != 0) {
            run_wasm_test.addArgs(run_args);
        } else {
            addWasmStaticLibRun(b, wasm_test_exe, build_wasm_provided_callable_app.output, &.{
                "--expected",
                "42",
                "--assert-alloc-balanced",
                "--min-allocs",
                "1",
            }, build_test_wasm_static_lib_runner_step, run_test_wasm_static_lib_step);

            for (wasm_static_lib_carts, wasm_static_lib_cart_outputs) |cart, wasm| {
                const cart_run_args = cart.run_args orelse continue;
                addWasmStaticLibRun(b, wasm_test_exe, wasm, cart_run_args, build_test_wasm_static_lib_runner_step, run_test_wasm_static_lib_step);
            }
        }
        run_wasm_test.step.dependOn(build_test_wasm_static_lib_runner_step);
        run_test_wasm_static_lib_step.dependOn(&run_wasm_test.step);
    }

    // Build the shared-library test fixture with `roc build` and verify it by
    // running a separate loader executable that dlopens it and calls its C API.
    {
        const output_target = nativeSharedArchiveTarget(b, target);
        const dylib_ext = switch (roc_target.classifyOs(output_target.resolved.result.os.tag)) {
            .windows => ".dll",
            .macos => ".dylib",
            .linux, .freebsd, .openbsd, .netbsd, .other => ".so",
        };

        const build_dylib_app = b.addRunArtifact(roc_exe);
        build_dylib_app.addArgs(&.{
            "build",
            "--opt=size",
            b.fmt("--target={s}", .{output_target.roc_name}),
        });
        const dylib_sources = test_fixtures.cachedRoot(&.{build_test_hosts_step});
        build_dylib_app.addFileArg(dylib_sources.path(b, "test/dylib/app.roc"));
        const dylib_output = build_dylib_app.addPrefixedOutputFileArg("--output=", b.fmt("app{s}", .{dylib_ext}));

        const dylib_loader_exe = b.addExecutable(.{
            .name = "dylib_loader",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/dylib/loader.zig"),
                .target = output_target.resolved,
                .optimize = optimize,
                .link_libc = true,
            }),
        });
        dylib_loader_exe.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(dylib_loader_exe, output_target.resolved);

        const install_dylib_loader = b.addInstallArtifact(dylib_loader_exe, .{});
        build_test_dylib_step.dependOn(&install_dylib_loader.step);
        run_test_dylib_step.dependOn(build_test_dylib_step);

        const run_dylib_test = b.addRunArtifact(dylib_loader_exe);
        run_dylib_test.step.dependOn(&install_dylib_loader.step);
        run_dylib_test.addFileArg(dylib_output);
        run_dylib_test.step.dependOn(&build_dylib_app.step);
        run_test_dylib_step.dependOn(&run_dylib_test.step);

        // Dead host code must be dead-code-eliminated while live host code
        // survives, checked by byte-scanning for marker data blobs (data works
        // on every object format, unlike symbol names—PE retains no internal
        // symbol names): the dead-hosted and dead-only-helper blobs must be
        // absent, and the blob shared with the live Host.double! path must be
        // present. (That roc_run_app/roc_main are exported and the hidden
        // roc_host_double is not is checked separately by the loader.)
        const dylib_dce_check_exe = b.addExecutable(.{
            .name = "dylib_dce_check",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/archive/archive_check.zig"),
                .target = target,
                .optimize = optimize,
            }),
        });
        dylib_dce_check_exe.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(dylib_dce_check_exe, target);
        build_test_dylib_step.dependOn(&dylib_dce_check_exe.step);
        const run_dylib_dce_check = b.addRunArtifact(dylib_dce_check_exe);
        run_dylib_dce_check.addFileArg(dylib_output);
        run_dylib_dce_check.addArgs(&.{
            "--absent",
            "ROC_DCE_CANARY_BLOB_7f3a9c",
            "--absent",
            "ROC_DCE_DEAD_HELPER_BLOB_28d0aa",
            "ROC_DCE_SHARED_BLOB_93e2c1",
        });
        run_dylib_dce_check.step.dependOn(&build_dylib_app.step);
        run_test_dylib_step.dependOn(&run_dylib_dce_check.step);
    }

    // Build the static-archive test fixture with `roc build`, link a consumer
    // executable against the produced archive, and run it. Also build the
    // hostless wasm32 archive and verify its contents.
    {
        const output_target = nativeSharedArchiveTarget(b, target);
        const archive_ext = if (output_target.resolved.result.os.tag == .windows) ".lib" else ".a";

        // These `roc build` runs follow `build_roc_step` so that `roc` is
        // hashed by its installed path whichever step was asked for (see
        // `addWasmStaticLibAppBuild`); `build-ci` links the consumer against
        // the first one's archive.
        const build_archive_app = b.addRunArtifact(roc_exe);
        build_archive_app.step.dependOn(build_roc_step);
        build_archive_app.addArgs(&.{
            "build",
            "--opt=dev",
            b.fmt("--target={s}", .{output_target.roc_name}),
        });
        const archive_sources = test_fixtures.cachedRoot(&.{build_test_hosts_step});
        build_archive_app.addFileArg(archive_sources.path(b, "test/archive/app.roc"));
        const archive_output = build_archive_app.addPrefixedOutputFileArg("--output=", b.fmt("app{s}", .{archive_ext}));

        const archive_consumer_exe = b.addExecutable(.{
            .name = "archive_consumer",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/archive/consumer.zig"),
                .target = output_target.resolved,
                .optimize = optimize,
                .link_libc = true,
                // A COFF /DEBUG link disables lld-link's /OPT:REF default, so
                // an unstripped Windows Debug build would keep the DCE canary
                // sections this test asserts are eliminated.
                .strip = true,
            }),
        });
        archive_consumer_exe.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(archive_consumer_exe, output_target.resolved);
        archive_consumer_exe.root_module.addObjectFile(archive_output);
        archive_consumer_exe.step.dependOn(&build_archive_app.step);

        archive_consumer_exe.link_gc_sections = true;
        // The consumer links the archive, so building it runs `roc build`.
        build_test_archive_step.dependOn(&archive_consumer_exe.step);
        run_test_archive_step.dependOn(build_test_archive_step);

        const run_archive_consumer = b.addRunArtifact(archive_consumer_exe);
        run_test_archive_step.dependOn(&run_archive_consumer.step);

        const build_wasm_archive_app = b.addRunArtifact(roc_exe);
        build_wasm_archive_app.step.dependOn(build_roc_step);
        build_wasm_archive_app.addArgs(&.{
            "build",
            "--opt=dev",
            "--target=wasm32",
        });
        build_wasm_archive_app.addFileArg(archive_sources.path(b, "test/archive/app.roc"));
        const wasm_archive_output = build_wasm_archive_app.addPrefixedOutputFileArg("--output=", "app-wasm32.a");

        const archive_check_exe = b.addExecutable(.{
            .name = "archive_check",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/archive/archive_check.zig"),
                .target = target,
                .optimize = optimize,
            }),
        });
        archive_check_exe.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(archive_check_exe, target);
        build_test_archive_step.dependOn(&archive_check_exe.step);

        const run_native_archive_dce_check = b.addRunArtifact(archive_check_exe);
        run_native_archive_dce_check.addFileArg(archive_consumer_exe.getEmittedBin());
        run_native_archive_dce_check.addArgs(&.{
            "--absent",
            "ROC_DCE_CANARY_BLOB_7f3a9c",
            "--absent",
            "ROC_DCE_DEAD_HELPER_BLOB_28d0aa",
            "ROC_DCE_SHARED_BLOB_93e2c1",
        });
        run_native_archive_dce_check.step.dependOn(&archive_consumer_exe.step);
        run_test_archive_step.dependOn(&run_native_archive_dce_check.step);

        const run_wasm_archive_check = b.addRunArtifact(archive_check_exe);
        run_wasm_archive_check.addArg("--archive");
        run_wasm_archive_check.addFileArg(wasm_archive_output);
        run_wasm_archive_check.addArg("roc_builtins");
        run_wasm_archive_check.step.dependOn(&build_wasm_archive_app.step);
        run_test_archive_step.dependOn(&run_wasm_archive_check.step);

        // The same app through the LLVM backend: `llvmObjectUsesPic` decides
        // PIC for that object, so the dev-backend archive above cannot cover it.
        const build_wasm_archive_app_llvm = b.addRunArtifact(roc_exe);
        build_wasm_archive_app_llvm.step.dependOn(build_roc_step);
        build_wasm_archive_app_llvm.addArgs(&.{
            "build",
            "--opt=speed",
            "--target=wasm32",
        });
        build_wasm_archive_app_llvm.addFileArg(archive_sources.path(b, "test/archive/app.roc"));
        const wasm_archive_llvm_output = build_wasm_archive_app_llvm.addPrefixedOutputFileArg("--output=", "app-wasm32-speed.a");

        // A wasm32 archive is handed to a foreign linker, so it must contain no
        // absolute data/table relocations or emcc cannot build a SIDE_MODULE
        // from it. Checked for both backends that produce these objects.
        const wasm_pic_check_exe = b.addExecutable(.{
            .name = "wasm_pic_check",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/archive/wasm_pic_check.zig"),
                .target = target,
                .optimize = optimize,
            }),
        });
        wasm_pic_check_exe.root_module.addImport("shim_io", createShimIoModule(b));
        configureBackend(wasm_pic_check_exe, target);
        build_test_archive_step.dependOn(&wasm_pic_check_exe.step);

        const run_wasm_pic_check_dev = b.addRunArtifact(wasm_pic_check_exe);
        run_wasm_pic_check_dev.addFileArg(wasm_archive_output);
        run_wasm_pic_check_dev.step.dependOn(&build_wasm_archive_app.step);
        run_test_archive_step.dependOn(&run_wasm_pic_check_dev.step);

        const run_wasm_pic_check_llvm = b.addRunArtifact(wasm_pic_check_exe);
        run_wasm_pic_check_llvm.addFileArg(wasm_archive_llvm_output);
        run_wasm_pic_check_llvm.step.dependOn(&build_wasm_archive_app_llvm.step);
        run_test_archive_step.dependOn(&run_wasm_pic_check_llvm.step);
    }

    // Check fx platform test coverage convenience step
    const check_test_asset_coverage_inner = CheckTestAssetCoverageStep.create(b);
    run_check_test_asset_coverage_step.dependOn(&check_test_asset_coverage_inner.step);

    const stack_overflow_test_helper_exe = addStackOverflowTestHelper(b, roc_modules, target, optimize);
    const install_stack_overflow_test_helper = b.addInstallArtifact(stack_overflow_test_helper_exe, .{});
    const stack_overflow_test_options = b.addOptions();
    stack_overflow_test_options.addOptionPathUntracked("helper_path", stack_overflow_test_helper_exe.getEmittedBin());
    const stack_overflow_test_options_module = stack_overflow_test_options.createModule();
    build_test_zig_step.dependOn(&install_stack_overflow_test_helper.step);

    // Create and add module tests
    const module_tests_result = roc_modules.createModuleTests(b, target, optimize, zstd, test_filters, stack_budget.roc_stack_size);
    const tests_summary = TestsSummaryStep.create(b, test_filters, module_tests_result.forced_passes);
    if (builtin.os.tag == .windows) {
        // Zig 0.16's Windows test runner IPC can time out while many Roc test
        // binaries are starting at once. Keep the same tests, but start them
        // in a deterministic order.
        //
        // Only the summary's own runs are chained. The public run-test-zig-*
        // steps get separate, unchained runs via `TestSuiteRegistry`, so asking
        // for one suite never drags in the whole chain -- see the note there.
        tests_summary.setRunSerialization();
    }

    // The Zig unit tests on a 32-bit host. Each suite joins the step
    // src/build/arm32_unit.zig names, which also says which suites are left
    // out and why. Only a build configured for arm32 Linux builds them (see
    // `arm32_unit_jobs` in src/build/minici.zig).
    const targets_arm32_linux = target.result.cpu.arch == .arm and target.result.os.tag == .linux;
    for (arm32_unit.large_steps) |large| {
        _ = b.step(large.name, b.fmt("Run the {s} Zig unit tests built for arm32 Linux, under qemu-arm-static on the arm32 CPU floor", .{large.suite}));
    }
    if (!targets_arm32_linux) {
        const wrong_target = b.addFail("the arm32 unit test steps run test binaries built for arm32 Linux: configure the build with -Dtarget=arm-linux-musleabihf -Dcpu=generic+v7a+vfp3+neon");
        run_test_arm32_unit_step.dependOn(&wrong_target.step);
        for (arm32_unit.large_steps) |large| b.top_level_steps.get(large.name).?.step.dependOn(&wrong_target.step);
    }

    const test_suites = TestSuiteRegistry{
        .b = b,
        .summary = tests_summary,
        .build_test_zig_step = build_test_zig_step,
        .unit_test_runner = unit_test_runner,
        .wiring_run = if (enumerate_tests_for_wiring_check) run_test_wiring else null,
        .run_args = run_args,
        .targets_arm32_linux = targets_arm32_linux,
    };

    if (main_exe_result.machine_code_shim_test) |machine_code_shim_test| {
        test_suites.register(.{
            .step_suffix = "machine-code-shim",
            .description = "Run machine-code shim Zig tests",
            .compile = machine_code_shim_test,
        });
    }

    for (main_exe_result.boundary_link_tests, 0..) |maybe_test, index| {
        if (maybe_test) |boundary_test| test_suites.register(.{
            .step_suffix = if (index == 0) "machine-code-boundary-link" else "interpreter-boundary-link",
            .description = "Link canonical symbols through a real shim archive",
            .compile = boundary_test,
        });
    }

    if (main_exe_result.machine_code_shim_archive_test) |archive_test| {
        test_suites.register(.{
            .step_suffix = "machine-code-shim-archive",
            .description = "Run machine-code shim archive contract tests",
            .compile = archive_test,
        });
    }

    if (main_exe_result.archive_member_names_test) |names_test| {
        test_suites.register(.{
            .step_suffix = "archive-member-names",
            .description = "Run archive member-name rewriting tests",
            .compile = names_test,
        });
    }

    // The C-runtime default platform object (macOS and Windows) built for the
    // host with the shipped object's settings, linked into a test that counts
    // the instructions `roc_realloc` executes by single-stepping it with
    // ptrace. Only a Linux host can run that count, so elsewhere the test is
    // built without the object and skips.
    {
        const realloc_test = b.addTest(.{
            .name = "default_platform_realloc_test",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/default-platform-realloc/realloc_copy_test.zig"),
                .target = target,
                .optimize = .debug,
            }),
        });
        configureBackend(realloc_test, target);
        if (target.result.os.tag == .linux) {
            const realloc_runtime_obj = b.addObject(.{
                .name = "roc_default_c_runtime_realloc_test",
                .root_module = b.createModule(.{
                    .root_source_file = b.path("src/default_platform/c_runtime.zig"),
                    .target = target,
                    .optimize = .fast,
                    .strip = program_object_strip,
                    .omit_frame_pointer = false,
                    .pic = true,
                    .single_threaded = true,
                }),
            });
            realloc_runtime_obj.root_module.addImport("roc_str_view", roc_modules.roc_str_view);
            realloc_runtime_obj.root_module.addImport("roc_args", roc_modules.roc_args);
            realloc_runtime_obj.root_module.addImport("memory_fault", roc_modules.memory_fault);
            realloc_runtime_obj.root_module.addImport("shim_symbols", roc_modules.shim_symbols);
            const realloc_runtime_options = b.addOptions();
            realloc_runtime_options.addOption(bool, "include_process_entrypoint", false);
            realloc_runtime_obj.root_module.addOptions("default_platform_options", realloc_runtime_options);
            realloc_runtime_obj.root_module.stack_check = false;
            realloc_runtime_obj.root_module.link_libc = false;
            realloc_runtime_obj.bundle_compiler_rt = false;
            configureBackend(realloc_runtime_obj, target);
            realloc_test.root_module.addObject(realloc_runtime_obj);
        }
        test_suites.register(.{
            .step_suffix = "default-platform-realloc",
            .description = "Count the instructions the C-runtime default platform's roc_realloc executes per copied byte",
            .compile = realloc_test,
        });
    }

    // The Linux default platform object built for the host with the shipped
    // object's settings, linked into a test that calls its allocation functions
    // in forked children. The runtime builds only for Linux, so elsewhere the
    // test is built without the object and skips.
    {
        const heap_test = b.addTest(.{
            .name = "default_platform_heap_test",
            .root_module = b.createModule(.{
                .root_source_file = b.path("test/default-platform-heap/linux_heap_test.zig"),
                .target = target,
                .optimize = .debug,
            }),
        });
        configureBackend(heap_test, target);
        if (target.result.os.tag == .linux) {
            // `roc` links the runtime with LLD, whose unwind table layout and weak
            // symbols the runtime depends on.
            heap_test.use_llvm = true;
            heap_test.use_lld = true;
            heap_test.root_module.addObject(addDefaultPlatformObject(
                b,
                roc_modules,
                "roc_default_linux_runtime_heap_test",
                b.path("src/default_platform/linux_runtime.zig"),
                target,
                false,
            ));
        }
        test_suites.register(.{
            .step_suffix = "default-platform-heap",
            .description = "Check that the Linux default platform allocates when the program break cannot grow",
            .compile = heap_test,
        });
    }

    if (main_exe_result.machine_code_shim_archive_check) |machine_code_shim_archive_check| {
        run_check_machine_code_shim_archive_step.dependOn(machine_code_shim_archive_check);
    }

    const guarded_list_violation_exe = b.addExecutable(.{
        .name = "guarded_list_violation_test",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/collections/guarded_list_violation_test.zig"),
            .target = target,
            .optimize = .debug,
            .link_libc = true,
        }),
    });
    guarded_list_violation_exe.root_module.addImport("shim_io", createShimIoModule(b));
    guarded_list_violation_exe.root_module.addImport("collections", roc_modules.collections);
    guarded_list_violation_exe.root_module.addImport("check", roc_modules.check);
    guarded_list_violation_exe.root_module.addImport("layout", roc_modules.layout);
    guarded_list_violation_exe.root_module.addImport("lir", roc_modules.lir);
    guarded_list_violation_exe.root_module.addImport("postcheck", roc_modules.postcheck);

    // The RcEffect structural validator promises that a row whose fields
    // contradict each other is a compile error. This probe is a file that
    // makes such a row; the build requires compiling it to fail, and to fail
    // with the rule the row breaks.
    const rc_effect_rejected_row_probe = b.addObject(.{
        .name = "rc_effect_rejected_row_probe",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/base/rc_effect_rejected_row_probe.zig"),
            .target = target,
            .optimize = .debug,
        }),
    });
    rc_effect_rejected_row_probe.root_module.addImport("base", roc_modules.base);
    rc_effect_rejected_row_probe.expect_errors = .{
        .contains = "[rule: unique_result_without_source]",
    };

    const run_rc_effect_rejected_row_step = b.step(
        "run-test-rc-effect-rejected-row",
        "Check that a structurally invalid RcEffect row fails to compile",
    );
    run_rc_effect_rejected_row_step.dependOn(&rc_effect_rejected_row_probe.step);
    run_test_zig_step.dependOn(run_rc_effect_rejected_row_step);

    const run_guarded_list_violations_step = b.step(
        "run-test-guarded-list-violations",
        "Run guarded-list expected-failure checks",
    );
    const guarded_list_violation_cases = [_]struct {
        name: []const u8,
        list_name: []const u8,
    }{
        .{ .name = "span_append_move", .list_name = "guarded_list_violation_test.values" },
        .{ .name = "ptr_append_move", .list_name = "guarded_list_violation_test.values" },
        .{ .name = "span_ensure_move", .list_name = "guarded_list_violation_test.values" },
        .{ .name = "span_append_slice_move", .list_name = "guarded_list_violation_test.values" },
        .{ .name = "span_restore_below_range", .list_name = "guarded_list_violation_test.values" },
        .{ .name = "ptr_restore_below_index", .list_name = "guarded_list_violation_test.values" },
        .{ .name = "span_clear", .list_name = "guarded_list_violation_test.values" },
        .{ .name = "span_ownership_transfer", .list_name = "guarded_list_violation_test.values" },
        .{ .name = "lir_proc_specs", .list_name = "LirStore.proc_specs" },
        .{ .name = "lir_local_span", .list_name = "LirStore.local_ids" },
        .{ .name = "lifted_fns", .list_name = "monotype_lifted.Program.fns" },
        .{ .name = "lifted_expr_ids", .list_name = "monotype_lifted.Program.expr_ids" },
        .{ .name = "mono_exprs", .list_name = "monotype.Program.exprs" },
        .{ .name = "mono_type_spans", .list_name = "monotype.Type.Store.spans" },
        .{ .name = "mono_type_fields", .list_name = "monotype.Type.Store.fields" },
        .{ .name = "lambda_mono_type_spans", .list_name = "lambda_mono.Type.Store.spans" },
    };
    for (guarded_list_violation_cases) |case| {
        const run_violation = b.addRunArtifact(guarded_list_violation_exe);
        run_violation.addArg(case.name);
        run_violation.expectStdErrMatch(b.fmt("guarded list invalidated: {s}", .{case.list_name}));
        run_guarded_list_violations_step.dependOn(&run_violation.step);
    }
    build_test_zig_step.dependOn(&guarded_list_violation_exe.step);
    run_test_zig_step.dependOn(run_guarded_list_violations_step);

    for (module_tests_result.tests) |module_test| {
        // Standalone module tests have fresh roots, so display-version imports
        // must be declared separately from the production modules.
        if (std.mem.eql(u8, module_test.test_step.name, "base") or std.mem.eql(u8, module_test.test_step.name, "lsp")) {
            module_test.test_step.root_module.addImport("compiler_version", compiler_version_module);
        }

        // Add compiled builtins to tests that canonicalize ordinary modules
        // or read the baked Builtin module.
        if (std.mem.eql(u8, module_test.test_step.name, "can") or std.mem.eql(u8, module_test.test_step.name, "check") or std.mem.eql(u8, module_test.test_step.name, "eval") or std.mem.eql(u8, module_test.test_step.name, "compile") or std.mem.eql(u8, module_test.test_step.name, "docs") or std.mem.eql(u8, module_test.test_step.name, "lsp") or std.mem.eql(u8, module_test.test_step.name, "lsp_unit") or std.mem.eql(u8, module_test.test_step.name, "lsp_integration")) {
            module_test.test_step.root_module.addImport("compiled_builtins", compiled_builtins_module);
            module_test.test_step.step.dependOn(&write_compiled_builtins.step);
        }

        if (std.mem.eql(u8, module_test.test_step.name, "repl")) {
            module_test.test_step.root_module.addImport("bytebox", bytebox.module("bytebox"));
        }

        if (std.mem.eql(u8, module_test.test_step.name, "base")) {
            module_test.test_step.root_module.addImport("stack_overflow_test_options", stack_overflow_test_options_module);
        }

        // Compile tests lower real apps to LIR and hand the result to the LLVM
        // backend to assert on what it emits. Building the LLVM module is pure
        // Zig (the vendored IR builder), so no LLVM library linkage is needed.
        if (std.mem.eql(u8, module_test.test_step.name, "compile")) {
            module_test.test_step.root_module.addImport("llvm_codegen", llvm_codegen_module);
            module_test.test_step.root_module.addImport("postcheck", roc_modules.postcheck);
        }

        if (std.mem.eql(u8, module_test.test_step.name, "glue")) {
            llvm_support.add(module_test.test_step);
        }

        // Add bytebox and wasm32 builtins to eval tests for wasm backend testing
        if (std.mem.eql(u8, module_test.test_step.name, "eval")) {
            module_test.test_step.root_module.addImport("bytebox", bytebox.module("bytebox"));
            module_test.test_step.root_module.addImport("wasm32_builtins", wasm32_builtins_module);
            module_test.test_step.root_module.addImport("wasm32v1_builtins", wasm32v1_builtins_module);
            const compile_build_module = b.createModule(.{
                .root_source_file = b.path("src/compile/compile_build.zig"),
            });
            compile_build_module.addImport("tracy", roc_modules.tracy);
            compile_build_module.addImport("build_options", roc_modules.build_options);
            compile_build_module.addImport("ctx", roc_modules.ctx);
            compile_build_module.addImport("builtins", roc_modules.builtins);
            compile_build_module.addImport("collections", roc_modules.collections);
            compile_build_module.addImport("base", roc_modules.base);
            compile_build_module.addImport("types", roc_modules.types);
            compile_build_module.addImport("parse", roc_modules.parse);
            compile_build_module.addImport("can", roc_modules.can);
            compile_build_module.addImport("check", roc_modules.check);
            compile_build_module.addImport("reporting", roc_modules.reporting);
            compile_build_module.addImport("layout", roc_modules.layout);
            compile_build_module.addImport("eval", module_test.test_step.root_module);
            compile_build_module.addImport("unbundle", roc_modules.unbundle);
            compile_build_module.addImport("roc_target", roc_modules.roc_target);
            compile_build_module.addImport("compiled_builtins", compiled_builtins_module);
            compile_build_module.addImport("compiler_platform_sources", roc_modules.compiler_platform_sources);
            module_test.test_step.root_module.addImport("compile_build", compile_build_module);
            llvm_support.add(module_test.test_step);
        }

        // Backend tests need the wasm host object and builtins for WASM linking tests
        if (std.mem.eql(u8, module_test.test_step.name, "backend")) {
            module_test.test_step.step.dependOn(wasm_host_step);
            module_test.test_step.step.dependOn(&wasm_host_fixture_files.step);
            module_test.test_step.root_module.addImport("wasm_host_fixture", wasm_host_fixture_module);
            module_test.test_step.root_module.addImport("wasm32_builtins", wasm32_builtins_module);
            module_test.test_step.root_module.addImport("bytebox", bytebox.module("bytebox"));
        }

        if (std.mem.eql(u8, module_test.test_step.name, "repl")) {
            llvm_support.add(module_test.test_step);
        }

        const test_exe_name = module_test.test_step.name;

        // The `base` module's tests exec a helper binary, so it must be
        // installed first. Hoisted into an explicitly typed local because
        // peer-type resolution on an inline conditional slice literal inside a
        // struct literal field is fragile.
        const module_deps: []const *Step = if (std.mem.eql(u8, test_exe_name, "base"))
            &.{&install_stack_overflow_test_helper.step}
        else
            &.{};

        test_suites.register(.{
            .step_suffix = b.fmt("module-{s}", .{test_exe_name}),
            .description = b.fmt("Run {s} Zig module tests", .{test_exe_name}),
            .compile = module_test.test_step,
            .deps = module_deps,
            .default_step = true,
            .inventory = .module_tests,
        });
    }

    // Relocatable loader unit tests: the loader is a vendored module the
    // compiler imports, not a module with its own test step, so its test
    // decls need a dedicated test compile. They call mprotect through libc.
    const relocatable_loader_test = addRelocatableLoaderTest(b, target, optimize, test_filters);
    test_suites.register(.{
        .step_suffix = "relocatable-loader",
        .description = "Run relocatable loader Zig unit tests",
        .compile = relocatable_loader_test,
    });

    // fast_mem again, optimized: only optimized code relies on the upper bits
    // of a C argument narrower than a register.
    if (targets_arm32_linux) {
        const optimized_fast_mem_test = roc_modules.createModuleTest(b, .fast_mem, target, .ReleaseFast, null, &.{}, stack_budget.roc_stack_size);
        unit_test_runner.configure(optimized_fast_mem_test);
        const run = addArm32Run(b, optimized_fast_mem_test);
        run.setName("run test fast_mem, optimized, for arm32");
        run_test_arm32_unit_step.dependOn(&run.step);
    }

    const lsp_integration_test_harness_module = createTestHarnessModule(b, roc_modules);
    const lsp_integration_runner_exe = b.addExecutable(.{
        .name = "parallel_lsp_integration_runner",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/lsp/test/parallel_integration_runner.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
            .imports = &.{
                .{ .name = "test_harness", .module = lsp_integration_test_harness_module },
                .{ .name = "integration_specs", .module = roc_modules.lsp_integration },
            },
        }),
    });
    lsp_integration_runner_exe.root_module.addImport("shim_io", createShimIoModule(b));
    lsp_integration_runner_exe.root_module.linkLibrary(zstd.artifact("zstd"));
    add_tracy(b, roc_modules.build_options, lsp_integration_runner_exe, target, false, flag_enable_tracy);
    lsp_integration_runner_exe.step.dependOn(&write_compiled_builtins.step);
    build_test_lsp_integration_runner_step.dependOn(&lsp_integration_runner_exe.step);

    const run_lsp_integration = if (targets_arm32_linux) addArm32Run(b, lsp_integration_runner_exe) else b.addRunArtifact(lsp_integration_runner_exe);
    run_lsp_integration.stdio = .inherit;
    for (test_filters) |filter| {
        run_lsp_integration.addArg("--filter");
        run_lsp_integration.addArg(filter);
    }
    if (run_args.len != 0) run_lsp_integration.addArgs(run_args);
    run_lsp_integration.addPassthruArgs();

    const run_lsp_integration_step = b.step(
        "run-test-zig-module-lsp_integration",
        "Run LSP integration tests in parallel",
    );
    run_lsp_integration_step.dependOn(&run_lsp_integration.step);
    if (targets_arm32_linux) {
        if (arm32_unit.stepFor("module-lsp_integration")) |name| b.top_level_steps.get(name).?.step.dependOn(run_lsp_integration_step);
    }

    b.default_step.dependOn(&lsp_integration_runner_exe.step);
    build_test_zig_step.dependOn(&lsp_integration_runner_exe.step);
    run_test_zig_step.dependOn(&run_lsp_integration.step);

    // Build-helper unit tests: test_harness.zig and stack_probe.zig are only
    // consumed as module imports by executables, so they need their own test root.
    const build_helpers_test = b.addTest(.{
        .name = "build_helpers",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/helpers_test_root.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
            .imports = &.{
                .{ .name = "collections", .module = roc_modules.collections },
                .{ .name = "build_options", .module = roc_modules.build_options },
            },
        }),
        .filters = test_filters,
    });
    test_suites.register(.{
        .step_suffix = "build-helpers",
        .description = "Run build-helper Zig unit tests",
        .compile = build_helpers_test,
    });

    // CLI runner unit tests: parallel_cli_runner.zig is an executable root, so
    // its test decls are only collected by this dedicated test compile.
    const cli_runner_unit_test = b.addTest(.{
        .name = "cli_runner_unit",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/cli/test/parallel_cli_runner.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
            .imports = &.{
                .{ .name = "base", .module = roc_modules.base },
                .{ .name = "test_harness", .module = createTestHarnessModule(b, roc_modules) },
                .{ .name = "collections", .module = roc_modules.collections },
                .{ .name = "backend", .module = roc_modules.backend },
                .{ .name = "builtins", .module = roc_modules.builtins },
                .{ .name = "bytebox", .module = bytebox.module("bytebox") },
                .{ .name = "build_options", .module = roc_modules.build_options },
                .{ .name = "compiler_identity", .module = roc_modules.compiler_identity },
                .{ .name = "roc_target", .module = roc_modules.roc_target },
                .{ .name = "msvc_runtime", .module = b.createModule(.{ .root_source_file = b.path("src/echo_platform/msvc_runtime.zig") }) },
                .{ .name = "artifact_store", .module = b.createModule(.{ .root_source_file = b.path("src/compile/artifact_store.zig"), .imports = &.{.{ .name = "base", .module = roc_modules.base }} }) },
            },
        }),
        .filters = test_filters,
    });
    cli_runner_unit_test.root_module.addOptions("cli_test_options", cli_test_options);
    test_suites.register(.{
        .step_suffix = "cli-runner-unit",
        .description = "Run CLI runner Zig unit tests",
        .compile = cli_runner_unit_test,
    });

    // Strategy differential runner unit tests: like parallel_cli_runner.zig
    // above, the runner is an executable root, so its test decls need a
    // dedicated test compile.
    const strategy_differential_runner_unit_test = b.addTest(.{
        .name = "strategy_differential_runner_unit",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/eval/test/strategy_differential_runner.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
        }),
        .filters = test_filters,
    });
    configureBackend(strategy_differential_runner_unit_test, target);
    roc_modules.addAll(strategy_differential_runner_unit_test);
    strategy_differential_runner_unit_test.root_module.addImport("compiled_builtins", compiled_builtins_module);
    strategy_differential_runner_unit_test.root_module.addImport("bytebox", bytebox.module("bytebox"));
    strategy_differential_runner_unit_test.root_module.addImport("test_harness", createTestHarnessModule(b, roc_modules));
    strategy_differential_runner_unit_test.root_module.addImport("simd_test_sources", simd_test_sources_module);
    strategy_differential_runner_unit_test.step.dependOn(&write_compiled_builtins.step);
    llvm_support.add(strategy_differential_runner_unit_test);
    test_suites.register(.{
        .step_suffix = "strategy-differential-runner-unit",
        .description = "Run strategy differential runner Zig unit tests",
        .compile = strategy_differential_runner_unit_test,
    });

    // Tidy unit tests: ci/tidy.zig is an executable root, so like
    // parallel_cli_runner.zig above its test decls need a dedicated test compile.
    const tidy_unit_test = b.addTest(.{
        .name = "tidy_unit",
        .root_module = b.createModule(.{
            .root_source_file = b.path("ci/tidy.zig"),
            .target = target,
            .optimize = optimize,
        }),
        .filters = test_filters,
    });
    test_suites.register(.{
        .step_suffix = "tidy-unit",
        .description = "Run tidy Zig unit tests",
        .compile = tidy_unit_test,
    });

    // ci/restamp_zig_cache.zig is an executable root too.
    const restamp_zig_cache_test = b.addTest(.{
        .name = "restamp_zig_cache",
        .root_module = b.createModule(.{
            .root_source_file = b.path("ci/restamp_zig_cache.zig"),
            .target = target,
            .optimize = optimize,
        }),
        .filters = test_filters,
    });
    test_suites.register(.{
        .step_suffix = "restamp-zig-cache",
        .description = "Run Zig cache re-stamping tool unit tests",
        .compile = restamp_zig_cache_test,
    });

    // LLVM backend aggregator test: src/backend/llvm/mod.zig is not the root of
    // the llvm_codegen module, so its refAllDecls compile coverage needs its own
    // test compile.
    const backend_llvm_test = b.addTest(.{
        .name = "backend_llvm",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/backend/llvm/mod.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
            .imports = &.{
                .{ .name = "base", .module = roc_modules.base },
                .{ .name = "collections", .module = roc_modules.collections },
                .{ .name = "backend", .module = roc_modules.backend },
                .{ .name = "layout", .module = roc_modules.layout },
                .{ .name = "lir", .module = roc_modules.lir },
                .{ .name = "ctx", .module = roc_modules.ctx },
                .{ .name = "builtins", .module = roc_modules.builtins },
                .{ .name = "build_options", .module = roc_modules.build_options },
                .{ .name = "roc_target", .module = roc_modules.roc_target },
                .{ .name = "vendor_llvm_ir", .module = roc_modules.vendor_llvm_ir },
                .{ .name = "proc_record", .module = roc_modules.proc_record },
                .{ .name = "boxy_runtime", .module = roc_modules.boxy_runtime },
            },
        }),
        .filters = test_filters,
    });
    llvm_support.add(backend_llvm_test);
    test_suites.register(.{
        .step_suffix = "backend-llvm",
        .description = "Run LLVM backend aggregator Zig tests",
        .compile = backend_llvm_test,
    });

    const cli_io_writer_test_helper = b.addExecutable(.{
        .name = "cli_io_writer_test_helper",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/cli/io_writer_test_helper.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
        }),
    });
    cli_io_writer_test_helper.root_module.addImport("shim_io", createShimIoModule(b));
    cli_io_writer_test_helper.root_module.addImport("reporting", roc_modules.reporting);
    cli_io_writer_test_helper.root_module.addImport("ctx", roc_modules.ctx);
    const install_cli_io_writer_test_helper = b.addInstallArtifact(cli_io_writer_test_helper, .{});
    const cli_test_helpers = b.addOptions();
    cli_test_helpers.addOptionPathUntracked("cli_io_writer_test_helper_path", cli_io_writer_test_helper.getEmittedBin());

    // These suites each link the whole compiler, so they share one test binary
    // instead of each linking a copy of it. Every suite's runs select the tests
    // under its own namespace in `src/compiler_test_suites.zig`.
    const compiler_suites_test = roc_test_binaries.add(.{ .name = "compiler_suites_test", .root = "src/compiler_test_suites.zig", .links_llvm = true });
    // lir-inline and trmc-lir drive the interpreter thousands of frames deep;
    // trmc-lir proves the Debug call-depth guard fires first, which needs the
    // same native stack the other interpreter-driving binaries get, otherwise
    // the stack runs out before the guard does and the fault replaces the
    // deterministic crash under test.
    compiler_suites_test.stack_size = stack_budget.roc_stack_size;
    compiler_suites_test.root_module.addOptions("fixture_options", fixture_options);
    compiler_suites_test.root_module.addImport("compiler_version", compiler_version_module);
    compiler_suites_test.root_module.addImport("compiler_identity", roc_modules.compiler_identity);
    compiler_suites_test.root_module.addOptions("cli_test_helpers", cli_test_helpers);
    modules.linkWatchPlatformLibs(compiler_suites_test, target);

    {
        // The install step is optional, so hoist the dep list into a local with
        // an explicit type: peer-type resolution on an inline
        // `if (c) &.{x} else &.{}` inside a struct literal field is fragile.
        const snapshot_deps: []const *Step = if (snapshot_exe_install) |install|
            &.{install}
        else
            &.{};

        test_suites.register(.{
            .step_suffix = "snapshot-tool",
            .description = "Run snapshot tool Zig tests",
            .compile = compiler_suites_test,
            .namespace = "snapshot_tool.",
            .deps = snapshot_deps,
        });
    }

    // Verifies every ```roc block in src/build/roc/Builtin.roc passes the
    // in-memory equivalent of `roc check`, and either runs as `roc test` (when
    // the block is only top-level expects) or evaluates.
    test_suites.register(.{
        .step_suffix = "builtin-doc",
        .description = "Run Builtin.roc doc code-block Zig tests",
        .compile = compiler_suites_test,
        .namespace = "eval.test.builtin_doc_tests.",
        .scratch_cwd = true,
    });

    test_suites.register(.{
        .step_suffix = "checked-root-graph",
        .description = "Run checked root graph Zig tests over source-built programs",
        .compile = compiler_suites_test,
        .namespace = "eval.test.checked_root_graph_test.",
    });

    test_suites.register(.{
        .step_suffix = "lir-inline",
        .description = "Run LIR inline Zig tests",
        .compile = compiler_suites_test,
        .namespace = "eval.test.lir_inline_test.",
    });

    test_suites.register(.{
        .step_suffix = "rc-conformance",
        .description = "Run RcEffect conformance sweep Zig tests",
        .compile = compiler_suites_test,
        .namespace = "eval.test.rc_conformance_tests.",
    });

    // The builtins' concurrent-release tests under ThreadSanitizer, which
    // reports a refcount decrement whose memory ordering lets one thread's
    // accesses race with another thread's free, on any architecture. The
    // same tests run without the sanitizer in the builtins module tests.
    // Zig ships a ThreadSanitizer runtime for Linux and macOS only, and it
    // cannot start under musl, so this binary targets the host and its system
    // libc rather than `target`. `build-ci` builds it, so MiniCI's
    // `run-test-builtins-tsan` job only runs it.
    const run_test_builtins_tsan_step = b.step("run-test-builtins-tsan", "Run the builtins' concurrent refcount tests under ThreadSanitizer");
    const tsan_target = hostToolTarget(b, optimize);
    const tsan_supported = (tsan_target.result.os.tag == .linux or tsan_target.result.os.tag == .macos) and
        (tsan_target.result.cpu.arch == .x86_64 or tsan_target.result.cpu.arch == .aarch64) and
        !tsan_target.result.abi.isMusl();
    if (tsan_supported) {
        const builtins_tsan_test = b.addTest(.{
            .name = "builtins_tsan_test",
            .root_module = b.createModule(.{
                .root_source_file = b.path("src/builtins/atomic_rc_test.zig"),
                .target = tsan_target,
                .optimize = optimize,
                .link_libc = true,
                .sanitize_thread = true,
            }),
        });
        var builtins_imports = roc_modules.builtins.import_table.iterator();
        while (builtins_imports.next()) |entry| builtins_tsan_test.root_module.addImport(entry.key_ptr.*, entry.value_ptr.*);
        build_test_zig_step.dependOn(&builtins_tsan_test.step);
        const run_builtins_tsan_test = b.addRunArtifact(builtins_tsan_test);
        if (run_args.len != 0) run_builtins_tsan_test.addArgs(run_args);
        run_test_builtins_tsan_step.dependOn(&run_builtins_tsan_test.step);
    } else {
        run_test_builtins_tsan_step.dependOn(&b.addFail("ThreadSanitizer needs a Linux (glibc) or macOS host on x86_64 or aarch64").step);
    }

    test_suites.register(.{
        .step_suffix = "trmc-lir",
        .description = "Run TRMC LIR Zig tests",
        .compile = compiler_suites_test,
        .namespace = "eval.test.trmc_lir_test.",
    });

    test_suites.register(.{
        .step_suffix = "cli-main",
        .description = "Run roc CLI main Zig tests",
        .compile = compiler_suites_test,
        .namespace = "cli.",
        .deps = &.{&install_cli_io_writer_test_helper.step},
    });

    // Add watch tests
    {
        const watch_test = b.addTest(.{
            .name = "watch_test",
            .root_module = b.createModule(.{
                .root_source_file = b.path("src/watch/watch.zig"),
                .target = target,
                .optimize = optimize,
                .link_libc = true,
            }),
            .filters = test_filters,
        });
        roc_modules.addAll(watch_test);
        add_tracy(b, roc_modules.build_options, watch_test, target, false, flag_enable_tracy);

        // Link platform-specific libraries for file watching
        modules.linkWatchPlatformLibs(watch_test, target);

        test_suites.register(.{
            .step_suffix = "watch-cli",
            .description = "Run watch command Zig tests",
            .compile = watch_test,
        });
    }

    // MiniCI output-filter tests.
    const minici_compile = b.addTest(.{
        .name = "minici_test",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/minici.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
            .imports = &.{
                .{ .name = "build_options", .module = roc_modules.build_options },
                .{ .name = "roc_target", .module = roc_modules.roc_target },
            },
        }),
        .filters = test_filters,
    });
    test_suites.register(.{
        .step_suffix = "minici",
        .description = "Run MiniCI output-filter Zig tests",
        .compile = minici_compile,
    });

    // Exercise two real registry runs without compiling the full aggregate.
    // ci/test_unit_report_isolation.py checks their distinct declared reports
    // and summaries under unchanged and runtime-filtered invocations.
    const report_isolation_summary = TestsSummaryStep.create(b, test_filters, 0);
    report_isolation_summary.addRun(&test_suites.configuredRun(.{
        .step_suffix = "minici",
        .description = "MiniCI report isolation fixture",
        .compile = minici_compile,
    }).step, minici_compile.name);
    report_isolation_summary.addRun(&test_suites.configuredRun(.{
        .step_suffix = "build-helpers",
        .description = "Build helper report isolation fixture",
        .compile = build_helpers_test,
    }).step, build_helpers_test.name);
    b.step("run-check-zig-test-reports", "Check isolated declared reports from two Zig test producers")
        .dependOn(report_isolation_summary.step);

    // Add check for forbidden patterns in type checker code
    const check_patterns = CheckTypeCheckerPatternsStep.create(b);
    run_check_type_checker_patterns_step.dependOn(&check_patterns.step);

    // Add check for @enumFromInt(0) usage
    const check_enum_from_int = CheckEnumFromIntZeroStep.create(b);
    run_check_enum_from_int_zero_step.dependOn(&check_enum_from_int.step);

    // Add check for unused variable suppression patterns
    const check_unused = CheckUnusedSuppressionStep.create(b);
    run_check_unused_suppression_step.dependOn(&check_unused.step);

    // Add check that deleted post-check output/remapping APIs do not reappear
    const check_postcheck_architecture = CheckPostcheckArchitectureStep.create(b);
    run_check_postcheck_architecture_step.dependOn(&check_postcheck_architecture.step);

    // Add check that semantic compiler stages do not recover missing data.
    const run_semantic_audit = ci_steps.SemanticAuditStep.create(b);
    run_check_semantic_audit_step.dependOn(run_semantic_audit);

    // Check for @panic and std.debug.panic in interpreter and builtins
    const check_panic = CheckPanicStep.create(b);
    run_check_panic_step.dependOn(&check_panic.step);

    // Check that every `unreachable` under src/ states its invariant
    const check_unreachable_rationale = CheckUnreachableRationaleStep.create(b);
    run_check_unreachable_rationale_step.dependOn(&check_unreachable_rationale.step);

    // Add check for global stdio usage in CLI code
    const check_cli_stdio = CheckCliGlobalStdioStep.create(b);
    run_check_cli_global_stdio_step.dependOn(&check_cli_stdio.step);

    run_test_zig_step.dependOn(tests_summary.step);

    b.default_step.dependOn(build_web_step);
    {
        const install = playground_test_install;
        b.default_step.dependOn(&install.step);
    }

    // Fmt zig code.
    const fmt_paths = [_]std.Build.LazyPath{ b.path("src"), b.path("build.zig") };
    const fmt = b.addFmt(.{ .paths = &fmt_paths });
    run_fmt_zig_step.dependOn(&fmt.step);

    const check_fmt = b.addFmt(.{ .paths = &fmt_paths, .check = true });
    run_check_zig_format_step.dependOn(&check_fmt.step);

    // Parser code coverage with kcov
    // Only supported on Linux ARM64, matching CI's coverage runner. Other local
    // targets still keep the run-coverage-parser step, but it reports unsupported
    // instead of invoking a kcov binary that cannot trace reliably on that host.
    //
    // Declaring these steps is also what asks zig for the lazy kcov package, so
    // on linux-aarch64 even a build that only wants the roc binary fails without
    // it. -Dcoverage=false skips the declaration, which is how a packager builds
    // roc without supplying kcov at all.
    const enable_coverage = b.option(bool, "coverage", "Declare the kcov coverage steps, which is what pulls in the kcov dependency (default: true; only has an effect on linux-aarch64)") orelse true;
    const is_linux_arm64 = target.result.os.tag == .linux and target.result.cpu.arch == .aarch64;
    const is_coverage_supported = is_linux_arm64 and enable_coverage;
    if (is_coverage_supported and isNativeishOrMusl(target)) {
        // Get the kcov dependency and build it from source
        // lazyDependency returns null on first pass; Zig re-runs build() after fetching
        if (b.lazyDependency("kcov", .{})) |kcov_dep| {
            // Create parse module unit tests for coverage
            // We only use the parse unit tests (not snapshot tool) because:
            // 1. They test the parser directly
            // 2. They don't require LLVM dependencies
            const parse_unit_test = b.addTest(.{
                .name = "parse_unit_coverage",
                .root_module = b.createModule(.{
                    .root_source_file = b.path("src/parse/mod.zig"),
                    .target = target,
                    .optimize = .debug, // Debug required for DWARF debug info
                }),
            });
            roc_modules.addModuleDependencies(parse_unit_test, .parse);

            // Install all artifacts
            const install_parse_test = b.addInstallArtifact(parse_unit_test, .{});

            const kcov_exe = kcov_dep.artifact("kcov");
            const install_kcov = b.addInstallArtifact(kcov_exe, .{});

            // Create output directories before running kcov
            const mkdir_step = b.addSystemCommand(&.{ "mkdir", "-p", "kcov-output/parser" });
            mkdir_step.setCwd(b.path("."));
            mkdir_step.step.dependOn(&install_parse_test.step);
            mkdir_step.step.dependOn(&install_kcov.step);

            // Run kcov on parse unit tests
            const run_parse_coverage = b.addSystemCommand(&.{"zig-out/bin/kcov"});
            // kcov includes all compiled files (including zig stdlib) in coverage.
            // Use --include-pattern to filter to only src/parse files.
            run_parse_coverage.addArg("--include-pattern=/src/parse/");
            run_parse_coverage.addArgs(&.{
                "kcov-output/parser",
                "zig-out/bin/parse_unit_coverage",
            });
            run_parse_coverage.setCwd(b.path("."));
            run_parse_coverage.step.dependOn(&mkdir_step.step);
            run_parse_coverage.step.dependOn(&install_parse_test.step);

            // Add coverage summary step that parses kcov JSON output
            const summary_step = CoverageSummaryStep.create(b, "kcov-output/parser", "parse_unit_coverage");
            summary_step.step.dependOn(&run_parse_coverage.step);

            // Eval coverage: builds a separate binary with coverage=true (comptime),
            // which DCEs dev/wasm backends, disables fork isolation, and forces
            // single-threaded—so kcov can trace the interpreter in-process.
            // Run separately via: zig build run-coverage-eval
            {
                const coverage_eval_step = b.step("run-coverage-eval", "Run eval tests with kcov code coverage");

                // Build a coverage-specific binary with the coverage build option.
                const eval_coverage_exe = b.addExecutable(.{
                    .name = "eval-coverage-runner",
                    .root_module = b.createModule(.{
                        .root_source_file = b.path("src/eval/test/parallel_runner.zig"),
                        .target = target,
                        .optimize = optimize,
                        .link_libc = true,
                    }),
                });
                configureBackend(eval_coverage_exe, target);
                roc_modules.addAll(eval_coverage_exe);
                eval_coverage_exe.root_module.addOptions("coverage_options", blk: {
                    const opts = b.addOptions();
                    opts.addOption(bool, "coverage", true);
                    break :blk opts;
                });
                eval_coverage_exe.root_module.addImport("compiled_builtins", compiled_builtins_module);
                eval_coverage_exe.root_module.addImport("bytebox", bytebox.module("bytebox"));
                eval_coverage_exe.root_module.addImport("test_harness", createTestHarnessModule(b, roc_modules));
                eval_coverage_exe.root_module.addImport("simd_test_sources", simd_test_sources_module);
                eval_coverage_exe.root_module.addImport("shim_io", createShimIoModule(b));
                eval_coverage_exe.step.dependOn(&write_compiled_builtins.step);
                llvm_support.add(eval_coverage_exe);

                const install_coverage_runner = b.addInstallArtifact(eval_coverage_exe, .{});

                const mkdir_eval = b.addSystemCommand(&.{ "mkdir", "-p", "kcov-output/eval" });
                mkdir_eval.setCwd(b.path("."));
                mkdir_eval.step.dependOn(&install_coverage_runner.step);
                mkdir_eval.step.dependOn(&install_kcov.step);

                const run_eval_coverage = b.addSystemCommand(&.{"zig-out/bin/kcov"});
                run_eval_coverage.addArg("--include-pattern=/src/eval/");
                run_eval_coverage.addArgs(&.{
                    "kcov-output/eval",
                    "zig-out/bin/eval-coverage-runner",
                });
                run_eval_coverage.setCwd(b.path("."));
                run_eval_coverage.step.dependOn(&mkdir_eval.step);
                run_eval_coverage.step.dependOn(&install_coverage_runner.step);
                run_eval_coverage.step.dependOn(&install_kcov.step);

                const eval_summary_step = CoverageSummaryStep.createWithOptions(b, "kcov-output/eval", "eval-coverage-runner", "EVAL", 0.0);
                eval_summary_step.step.dependOn(&run_eval_coverage.step);

                coverage_eval_step.dependOn(&eval_summary_step.step);
            }

            // Cross-compile for Windows to verify comptime branches compile
            const windows_target = b.resolveTargetQuery(.{
                .cpu_arch = .x86_64,
                .os_tag = .windows,
                .abi = .msvc,
            });
            const windows_parse_build = b.addTest(.{
                .name = "parse_windows_comptime",
                .root_module = b.createModule(.{
                    .root_source_file = b.path("src/parse/mod.zig"),
                    .target = windows_target,
                    .optimize = .debug,
                }),
            });
            roc_modules.addModuleDependencies(windows_parse_build, .parse);
            // Just compile, don't run - verifies Windows comptime branches
            build_coverage_tools_step.dependOn(&windows_parse_build.step);

            // The coverage tools step builds and installs the instrumented test and kcov.
            build_coverage_tools_step.dependOn(&install_parse_test.step);
            build_coverage_tools_step.dependOn(&install_kcov.step);

            run_coverage_parser_step.dependOn(build_coverage_tools_step);
            run_coverage_parser_step.dependOn(&summary_step.step);
        }
    } else if (!is_coverage_supported) {
        // On unsupported platforms, print a message
        const unsupported_step = buildChecksRun(b, "coverage-unsupported");
        run_coverage_parser_step.dependOn(&unsupported_step.step);
    }
    build_ci_step.dependOn(downstream_package.create(b, hostToolTarget(b, .debug)));
    build_ci_step.dependOn(build_roc_step);
    build_ci_step.dependOn(build_check_tools_step);
    build_ci_step.dependOn(build_check_glue_abi_step);
    build_ci_step.dependOn(build_snapshot_tool_step);
    build_ci_step.dependOn(build_test_zig_step);
    build_ci_step.dependOn(build_test_lsp_integration_runner_step);
    build_ci_step.dependOn(build_test_eval_runner_step);
    build_ci_step.dependOn(build_test_eval_host_effects_runner_step);
    build_ci_step.dependOn(build_test_strategy_differential_runner_step);
    build_ci_step.dependOn(build_web_step);
    // CI runs `run-test-repl-wasm` and `run-test-echo-wasm` on a shard after
    // MiniCI, so their native runners are built here with the modules.
    build_ci_step.dependOn(build_test_repl_wasm_runner_step);
    build_ci_step.dependOn(build_test_echo_wasm_runner_step);
    build_ci_step.dependOn(build_test_echo_native_runner_step);
    build_ci_step.dependOn(build_test_playground_runner_step);
    build_ci_step.dependOn(build_test_cli_runners_step);
    build_ci_step.dependOn(build_test_hosts_step);
    build_ci_step.dependOn(build_test_serialization_sizes_step);
    build_ci_step.dependOn(build_test_builtin_bake_reproducible_step);
    build_ci_step.dependOn(build_test_wasm_static_lib_runner_step);
    build_ci_step.dependOn(build_test_dylib_step);
    build_ci_step.dependOn(build_test_archive_step);
    build_ci_step.dependOn(build_coverage_tools_step);

    const fuzz = b.option(bool, "fuzz", "Build fuzz targets including AFL++ and tooling") orelse false;
    const is_windows = target.result.os.tag == .windows;
    // A distro AFL++'s afl-compiler-rt.o is built against glibc (it calls
    // glibc's fortified `__snprintf_chk`), so it cannot link into a musl
    // fuzz executable, the default Linux target.
    if (fuzz and use_system_afl and !no_bin and isNativeishOrMusl(target) and
        target.result.os.tag == .linux and target.result.abi.isMusl())
    {
        std.log.err("-Dfuzz with system AFL++ needs a glibc target on Linux: the system's afl-compiler-rt.o " ++
            "cannot link into a musl executable. Pass -Dtarget=native-native-gnu (or -Dsystem-afl=false " ++
            "to build AFL++ from source).", .{});
        std.process.exit(1);
    }

    // fx platform effectful functions test - only run when not cross-compiling
    if (isNativeishOrMusl(target)) {
        // Determine the appropriate target for the fx platform host library.
        // On Linux, we need to use musl explicitly because the CLI's findHostLibrary
        // looks for targets/x64musl/libhost.a first, and musl produces proper static binaries.
        const native_fx_target_dir = roc_target.RocTarget.fromStdTarget(target.result).toName();
        const fx_arch = target.result.cpu.arch;
        const fx_host_target, const fx_host_target_dir: ?[]const u8 = switch (roc_target.classifyOs(target.result.os.tag)) {
            .linux => if (fx_arch == .x86_64)
                .{ b.resolveTargetQuery(.{ .cpu_arch = .x86_64, .os_tag = .linux, .abi = .musl }), "x64musl" }
            else if (fx_arch == .aarch64)
                .{ b.resolveTargetQuery(.{ .cpu_arch = .aarch64, .os_tag = .linux, .abi = .musl }), "arm64musl" }
            else
                .{ target, native_fx_target_dir },
            // Windows: build for the native ABI. A gnu-ABI `zig build` lands in
            // x64mingw/arm64mingw and an MSVC one in x64win/arm64win, matching
            // what `roc build` picks as its default target.
            .windows => .{ target, native_fx_target_dir },
            .macos, .freebsd, .openbsd, .netbsd, .other => .{ target, native_fx_target_dir },
        };

        // Create fx test platform host static library
        const test_platform_fx_host_lib = createTestPlatformHostLib(
            b,
            "test_platform_fx_host",
            "test/fx/platform/host.zig",
            fx_host_target,
            optimize,
            roc_modules,
            strip,
            omit_frame_pointer,
            .{ .uses_stack_handler = true, .c_sources = fx_host_c_sources },
        );

        // Copy the fx test platform host library to the source directory
        const copy_test_fx_host = b.addWriteFiles();
        const test_fx_host_filename = if (target.result.os.tag == .windows) "host.lib" else "libhost.a";
        const fx_host_main_path = b.pathJoin(&.{ "test/fx/platform", test_fx_host_filename });
        const fx_host_archive = if (target.result.os.tag == .windows)
            test_platform_fx_host_lib.getEmittedBin()
        else
            FixArchivePaddingStep.create(b, test_platform_fx_host_lib.getEmittedBin());
        test_fixtures.copy(copy_test_fx_host, fx_host_archive, fx_host_main_path);

        // Also copy to the target-specific directory so findHostLibrary finds it
        const fx_host_target_path = if (fx_host_target_dir) |target_dir|
            b.pathJoin(&.{ "test/fx/platform/targets", target_dir, test_fx_host_filename })
        else
            null;
        if (fx_host_target_path) |target_path| {
            test_fixtures.copy(
                copy_test_fx_host,
                fx_host_archive,
                target_path,
            );
        }
        // The fx platform declares musl's self-relocating startup object as a
        // link input for its musl targets, beside the host library.
        if (fx_host_target_dir) |target_dir| {
            if (fx_host_target.result.os.tag == .linux and fx_host_target.result.abi.isMusl()) {
                test_fixtures.copy(
                    copy_test_fx_host,
                    muslStaticPieStartup(b, fx_host_target),
                    b.pathJoin(&.{ "test/fx/platform/targets", target_dir, "rcrt1.o" }),
                );
                if (llvmLibunwind(b, fx_host_target)) |unwinder| {
                    test_fixtures.copy(
                        copy_test_fx_host,
                        unwinder,
                        b.pathJoin(&.{ "test/fx/platform/targets", target_dir, "libunwind.a" }),
                    );
                }
            }
        }

        const final_fx_host_step = &copy_test_fx_host.step;

        // A Windows link uses only what the platform declares, so the C
        // runtime has to sit next to the host library.
        if (fx_host_target_dir) |target_dir| {
            if (copyWindowsRuntimeToTestPlatform(b, "fx", target_dir)) |copy_runtime| {
                final_fx_host_step.dependOn(copy_runtime);
            }
        }
        b.getInstallStep().dependOn(final_fx_host_step);

        const static_data_host_target_dir = fx_host_target_dir orelse native_fx_target_dir;
        const final_static_data_host_step = buildAndCopyTestPlatformHostLib(
            b,
            "static-data-host",
            fx_host_target,
            static_data_host_target_dir,
            optimize,
            roc_modules,
            strip,
            omit_frame_pointer,
        );
        b.getInstallStep().dependOn(final_static_data_host_step);

        const final_static_data_platform_step: *Step = if (std.mem.endsWith(u8, static_data_host_target_dir, "musl")) blk: {
            const copy_musl_runtime = b.addWriteFiles();
            test_fixtures.copy(
                copy_musl_runtime,
                b.path(b.pathJoin(&.{ "test/fx/platform/targets", static_data_host_target_dir, "crt1.o" })),
                b.pathJoin(&.{ "test/static-data-host/platform/targets", static_data_host_target_dir, "crt1.o" }),
            );
            test_fixtures.copy(
                copy_musl_runtime,
                b.path(b.pathJoin(&.{ "test/fx/platform/targets", static_data_host_target_dir, "libc.a" })),
                b.pathJoin(&.{ "test/static-data-host/platform/targets", static_data_host_target_dir, "libc.a" }),
            );
            copy_musl_runtime.step.dependOn(final_static_data_host_step);
            break :blk &copy_musl_runtime.step;
        } else if (copyWindowsRuntimeToTestPlatform(b, "static-data-host", static_data_host_target_dir)) |copy_windows_runtime| blk: {
            copy_windows_runtime.dependOn(final_static_data_host_step);
            break :blk copy_windows_runtime;
        } else final_static_data_host_step;
        b.getInstallStep().dependOn(final_static_data_platform_step);

        const final_provided_callable_host_step = buildAndCopyTestPlatformHostLib(
            b,
            "provided-callable-host",
            fx_host_target,
            static_data_host_target_dir,
            optimize,
            roc_modules,
            strip,
            omit_frame_pointer,
        );
        b.getInstallStep().dependOn(final_provided_callable_host_step);

        const final_provided_callable_platform_step: *Step = if (std.mem.endsWith(u8, static_data_host_target_dir, "musl")) blk: {
            const copy_musl_runtime = b.addWriteFiles();
            test_fixtures.copy(
                copy_musl_runtime,
                b.path(b.pathJoin(&.{ "test/fx/platform/targets", static_data_host_target_dir, "crt1.o" })),
                b.pathJoin(&.{ "test/provided-callable-host/platform/targets", static_data_host_target_dir, "crt1.o" }),
            );
            test_fixtures.copy(
                copy_musl_runtime,
                b.path(b.pathJoin(&.{ "test/fx/platform/targets", static_data_host_target_dir, "libc.a" })),
                b.pathJoin(&.{ "test/provided-callable-host/platform/targets", static_data_host_target_dir, "libc.a" }),
            );
            copy_musl_runtime.step.dependOn(final_provided_callable_host_step);
            break :blk &copy_musl_runtime.step;
        } else if (copyWindowsRuntimeToTestPlatform(b, "provided-callable-host", static_data_host_target_dir)) |copy_windows_runtime| blk: {
            copy_windows_runtime.dependOn(final_provided_callable_host_step);
            break :blk copy_windows_runtime;
        } else final_provided_callable_host_step;
        b.getInstallStep().dependOn(final_provided_callable_platform_step);

        const fx_platform_test = b.addTest(.{
            .name = "fx_platform_test",
            .root_module = b.createModule(.{
                .root_source_file = b.path("src/cli/test/fx_platform_test.zig"),
                .target = target,
                .optimize = optimize,
                // util.buildIsolatedTestEnvMap touches std.c (Zig 0.16 requires explicit link_libc).
                .link_libc = true,
                .imports = &.{
                    .{ .name = "test_harness", .module = createTestHarnessModule(b, roc_modules) },
                    .{ .name = "roc_target", .module = roc_modules.roc_target },
                },
            }),
            .filters = test_filters,
        });
        fx_platform_test.root_module.addOptions("fixture_options", fixture_options);

        test_suites.register(.{
            .step_suffix = "fx-platform",
            .description = "Run fx platform Zig tests",
            .compile = fx_platform_test,
            .fixture_root = true,
            .deps = &.{
                // The host library must be copied AND fixed before the test runs.
                final_fx_host_step,
                final_static_data_platform_step,
                final_provided_callable_platform_step,
                // The tests shell out to the roc CLI.
                build_roc_step,
            },
        });

        const http_arch = target.result.cpu.arch;
        const http_host_target, const http_host_target_dir: ?[]const u8 = switch (roc_target.classifyOs(target.result.os.tag)) {
            .linux => if (http_arch == .x86_64)
                .{ b.resolveTargetQuery(.{ .cpu_arch = .x86_64, .os_tag = .linux, .abi = .musl }), "x64musl" }
            else if (http_arch == .aarch64)
                .{ b.resolveTargetQuery(.{ .cpu_arch = .aarch64, .os_tag = .linux, .abi = .musl }), "arm64musl" }
            else
                .{ target, null },
            // Windows: build for the native ABI so a gnu-ABI `zig build` lands
            // in x64mingw/arm64mingw, matching `roc build`'s default target.
            .windows => .{ target, roc_target.RocTarget.fromStdTarget(target.result).toName() },
            .macos => if (http_arch == .x86_64) .{ target, "x64mac" } else if (http_arch == .aarch64) .{ target, "arm64mac" } else .{ target, null },
            .freebsd, .openbsd, .netbsd, .other => .{ target, null },
        };

        if (http_host_target_dir) |target_dir| {
            const final_http_host_step = buildAndCopyTestPlatformHostLib(
                b,
                "http-headers",
                http_host_target,
                target_dir,
                .fast,
                roc_modules,
                strip,
                omit_frame_pointer,
            );
            b.getInstallStep().dependOn(final_http_host_step);

            // A Windows link uses only what the platform declares, so the C
            // runtime has to sit next to the host library.
            if (copyWindowsRuntimeToTestPlatform(b, "http-headers", target_dir)) |copy_runtime| {
                final_http_host_step.dependOn(copy_runtime);
            }

            const http_app_exe_name = if (http_host_target.result.os.tag == .windows)
                "http_header_decoder_server_prebuilt.exe"
            else
                "http_header_decoder_server_prebuilt";
            const prebuilt_roc_cache_root = b.root.joinString(b.allocator, ".zig-cache/roc-prebuilt-cache") catch @panic("OOM");
            const http_prebuilt_roc_cache_dir = b.pathJoin(&.{ prebuilt_roc_cache_root, "http" });
            const build_http_app = addPrebuiltRocApp(b, roc_exe, build_roc_step, final_http_host_step, target_dir, http_prebuilt_roc_cache_dir, "test/http-headers/app.roc", http_app_exe_name);

            const http_header_decoder_platform_test = b.addTest(.{
                .name = "http_header_decoder_platform_test",
                .root_module = b.createModule(.{
                    .root_source_file = b.path("src/cli/test/http_header_decoder_platform_test.zig"),
                    .target = target,
                    .optimize = optimize,
                    .link_libc = true,
                    .imports = &.{.{ .name = "test_harness", .module = createTestHarnessModule(b, roc_modules) }},
                }),
                .filters = test_filters,
            });
            http_header_decoder_platform_test.root_module.addOptions("fixture_options", fixture_options);

            const prebuilt_paths = b.addOptions();
            prebuilt_paths.addOptionPathUntracked("app", build_http_app.output);
            http_header_decoder_platform_test.root_module.addOptions("prebuilt_paths", prebuilt_paths);
            test_suites.register(.{
                .step_suffix = "http-header-decoder-platform",
                .description = "Run HTTP header Decoder platform Zig test",
                .compile = http_header_decoder_platform_test,
                .fixture_root = true,
                .deps = &.{
                    final_http_host_step,
                    &build_http_app.run.step,
                    build_roc_step,
                },
            });

            const final_json_host_step = buildAndCopyTestPlatformHostLib(
                b,
                "json-decoder",
                http_host_target,
                target_dir,
                .fast,
                roc_modules,
                strip,
                omit_frame_pointer,
            );
            b.getInstallStep().dependOn(final_json_host_step);

            // A Windows link uses only what the platform declares, so the C
            // runtime has to sit next to the host library.
            if (copyWindowsRuntimeToTestPlatform(b, "json-decoder", target_dir)) |copy_runtime| {
                final_json_host_step.dependOn(copy_runtime);
            }

            const json_exe_ext = if (http_host_target.result.os.tag == .windows) ".exe" else "";
            const json_app_exe_name = b.fmt("json_decoder_prebuilt{s}", .{json_exe_ext});
            const json_camel_app_exe_name = b.fmt("json_decoder_camel_prebuilt{s}", .{json_exe_ext});
            const json_camel_direct_app_exe_name = b.fmt("json_decoder_camel_direct_prebuilt{s}", .{json_exe_ext});

            const build_json_app = addPrebuiltRocApp(b, roc_exe, build_roc_step, final_json_host_step, target_dir, b.pathJoin(&.{ prebuilt_roc_cache_root, "json" }), "test/json-decoder/app.roc", json_app_exe_name);
            const build_json_camel_app = addPrebuiltRocApp(b, roc_exe, build_roc_step, final_json_host_step, target_dir, b.pathJoin(&.{ prebuilt_roc_cache_root, "json-camel" }), "test/json-decoder/camel_app.roc", json_camel_app_exe_name);
            const build_json_camel_direct_app = addPrebuiltRocApp(b, roc_exe, build_roc_step, final_json_host_step, target_dir, b.pathJoin(&.{ prebuilt_roc_cache_root, "json-camel-direct" }), "test/json-decoder/camel_direct_app.roc", json_camel_direct_app_exe_name);

            const json_decoder_platform_test = b.addTest(.{
                .name = "json_decoder_platform_test",
                .root_module = b.createModule(.{
                    .root_source_file = b.path("src/cli/test/json_decoder_platform_test.zig"),
                    .target = target,
                    .optimize = optimize,
                    .link_libc = true,
                    .imports = &.{.{ .name = "test_harness", .module = createTestHarnessModule(b, roc_modules) }},
                }),
                .filters = test_filters,
            });
            json_decoder_platform_test.root_module.addOptions("fixture_options", fixture_options);

            const json_prebuilt_paths = b.addOptions();
            json_prebuilt_paths.addOptionPathUntracked("app", build_json_app.output);
            json_prebuilt_paths.addOptionPathUntracked("camel", build_json_camel_app.output);
            json_prebuilt_paths.addOptionPathUntracked("camel_direct", build_json_camel_direct_app.output);
            json_decoder_platform_test.root_module.addOptions("prebuilt_paths", json_prebuilt_paths);
            test_suites.register(.{
                .step_suffix = "json-decoder-platform",
                .description = "Run JSON Decoder platform Zig test",
                .compile = json_decoder_platform_test,
                .fixture_root = true,
                .deps = &.{
                    final_json_host_step,
                    &build_json_app.run.step,
                    &build_json_camel_app.run.step,
                    &build_json_camel_direct_app.run.step,
                    build_roc_step,
                },
            });
        }
    }

    var build_afl = false;
    if (!isNativeishOrMusl(target)) {
        std.log.warn("Cross compilation does not support fuzzing (Only building repro executables)", .{});
    } else if (is_windows) {
        // Windows does not support fuzzing - only build repro executables
    } else {
        build_afl = true;
    }
    // Built once and shared by every fuzz target. Null until the lazy AFL++
    // dependencies have been fetched.
    const vendored_afl: ?VendoredAfl = if (fuzz and build_afl and !no_bin and !use_system_afl)
        addVendoredAfl(b, target)
    else
        null;

    const names: []const []const u8 = &.{
        "tokenize",
        "parse",
        "format",
        "canonicalize",
        "typecheck",
        "build",
        "build-errors",
        "build-incremental",
        "cache-decode",
        "check-syntax",
        "eval",
        "eval-llvm",
    };
    // Replays the checked-in corpus `test/fuzzing/corpus/<name>/` through every
    // target's repro executable (see test/fuzzing/README.md). A target without a
    // corpus directory fails this step, not configuration.
    const run_test_fuzz_corpus_step = b.step("run-test-fuzz-corpus", "Replay the checked-in fuzz corpus through every fuzz target's repro executable");
    const build_repro_step = b.step("build-repro", "Build every fuzz target's repro executable");

    // The typed fuzz generators look up Builtin.roc's associated functions at
    // comptime. Builtin.roc is scanned natively here, once, because Zig's
    // comptime evaluator takes minutes to scan its megabyte of source, and
    // would do so again in every fuzz target that compiles the generators.
    const builtin_surface_gen_exe = b.addExecutable(.{
        .name = "builtin_surface_gen",
        .root_module = b.createModule(.{
            .root_source_file = b.path("test/fuzzing/builtin_surface_gen.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
        }),
    });
    configureBackend(builtin_surface_gen_exe, b.graph.host);
    const builtin_surface_gen = b.addRunArtifact(builtin_surface_gen_exe);
    builtin_surface_gen.addFileArg(b.path(builtin_roc_path));
    const builtin_surface_table_module = b.createModule(.{
        .root_source_file = builtin_surface_gen.addOutputFileArg("builtin_surface_table.zig"),
    });
    for (names) |name| {
        const repro_exe = add_fuzz_target(
            b,
            fuzz,
            build_afl,
            use_system_afl,
            vendored_afl,
            no_bin,
            run_args,
            target,
            optimize,
            roc_modules,
            compiled_builtins_module,
            write_compiled_builtins,
            flag_enable_tracy,
            llvm_support,
            builtin_surface_table_module,
            build_repro_step,
            name,
        );
        if (!no_bin) {
            const replay = b.addRunArtifact(repro_exe);
            replay.setName(b.fmt("replay fuzz corpus {s}", .{name}));
            replay.addDirectoryArg(b.path(b.fmt("test/fuzzing/corpus/{s}", .{name})));
            // Re-run whenever asked: the corpus is the input, and a Run step does
            // not hash a directory argument's contents.
            replay.has_side_effects = true;
            run_test_fuzz_corpus_step.dependOn(&replay.step);
        }
    }

    // Checks every snapshot program and a set of generated ones with ground type
    // sharing on and off (design.md "Shared Ground Types"). Only full CI runs
    // and people run it: no other step depends on it.
    const ground_sharing_differential_exe = b.addExecutable(.{
        .name = "ground-sharing-differential",
        .root_module = b.createModule(.{
            .root_source_file = b.path("test/fuzzing/ground_sharing_differential.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
        }),
    });
    ground_sharing_differential_exe.root_module.addImport("shim_io", createShimIoModule(b));
    configureBackend(ground_sharing_differential_exe, target);
    roc_modules.addAll(ground_sharing_differential_exe);
    ground_sharing_differential_exe.root_module.addImport("compiled_builtins", compiled_builtins_module);
    ground_sharing_differential_exe.root_module.addImport("lowering_policy", createLoweringPolicyModule(b, roc_modules));
    ground_sharing_differential_exe.root_module.addImport("builtin_surface_table", builtin_surface_table_module);
    ground_sharing_differential_exe.step.dependOn(&write_compiled_builtins.step);
    const run_test_ground_sharing_differential_step = b.step("run-test-ground-sharing-differential", "Check every snapshot and generated program with ground type sharing on and off and require the same reports and types");
    if (no_bin) {
        run_test_ground_sharing_differential_step.dependOn(&ground_sharing_differential_exe.step);
    } else {
        const run_ground_sharing_differential = b.addRunArtifact(ground_sharing_differential_exe);
        run_ground_sharing_differential.setCwd(b.path("."));
        run_ground_sharing_differential.addArg("--scratch-dir");
        _ = run_ground_sharing_differential.addOutputDirectoryArg("ground-sharing-differential");
        run_ground_sharing_differential.addArgs(run_args);
        run_ground_sharing_differential.addPassthruArgs();
        // The snapshots it reads are not inputs the Run step hashes.
        run_ground_sharing_differential.has_side_effects = true;
        run_test_ground_sharing_differential_step.dependOn(&run_ground_sharing_differential.step);
    }

    test_fixtures.addUpdateStep(&.{build_test_hosts_step});

    // After every suite is registered, so each report precedes the separator.
    tests_summary.finish();

    // CI packs each MiniCI shard's build artifact with this tool, right after
    // `build-ci` (see src/build/minici_pack.zig). It records where `build-ci`
    // left every cache entry, so it comes after every other step is defined.
    const minici_pack_exe = b.addExecutable(.{
        .name = "minici-pack",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/minici_pack.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
        }),
    });
    minici_pack_exe.root_module.addImport("build_options", roc_modules.build_options);
    minici_pack_exe.root_module.addImport("roc_target", roc_modules.roc_target);
    minici_pack_exe.root_module.addImport("cache_roots", cache_roots.addOptions(b).createModule());
    b.step("build-minici-pack", "Build the tool that lists what each MiniCI shard's build artifact carries").dependOn(&b.addInstallArtifact(minici_pack_exe, .{}).step);

    // Last, so that every top-level step exists -- including the ones created
    // inside addMainExe.
    assertGranularTestStepsAreIsolated(b);
    splitArm32FunctionSections(b);
}

/// ARM32 branches reach 32 MB, and LLD places range-extension thunks only
/// between input sections, so an ARM32 binary whose monolithic `.text` is
/// larger fails to link with "InputSection too large for range extension
/// thunk". Debug test binaries and runners that link most of the compiler are
/// that large, so every ELF compile step for 32-bit ARM emits one section per
/// function (`splitCompilerSections` does this, and more, for the compiler
/// executables on every target).
fn splitArm32FunctionSections(b: *std.Build) void {
    var visited: std.AutoHashMapUnmanaged(*Step, void) = .empty;
    defer visited.deinit(b.allocator);
    var pending: std.ArrayList(*Step) = .empty;
    defer pending.deinit(b.allocator);
    for (b.top_level_steps.values()) |top_level| {
        pending.append(b.allocator, &top_level.step) catch @panic("OOM while walking the build graph");
    }
    while (pending.pop()) |step| {
        const entry = visited.getOrPut(b.allocator, step) catch @panic("OOM while walking the build graph");
        if (entry.found_existing) continue;
        if (step.cast(Step.Compile)) |compile| {
            const compile_target = compile.rootModuleTarget();
            if (compile_target.cpu.arch.isArm() and compile_target.ofmt == .elf) compile.link_function_sections = true;
        }
        pending.appendSlice(b.allocator, step.dependencies.items) catch @panic("OOM while walking the build graph");
    }
}

/// Configure-time guard: a public `run-test-zig-*` step must pull exactly the
/// explicitly declared number of Zig test binaries into its graph. That is one
/// by default; custom executable-backed runners declare zero below.
///
/// On Windows `TestsSummaryStep` chains its registered runs so that test
/// binaries start one at a time. Pointing a granular step at the *same*
/// `Step.Run` that the chain owns makes that step inherit the whole chain
/// prefix: `run-test-zig-minici` (~11 std-only string-parsing tests, ~2s) once
/// re-ran 41 unrelated binaries and took 441s, and MiniCI replayed that prefix
/// once per affected job. `TestSuiteRegistry.register` makes that shape
/// unrepresentable; this re-checks the finished graph in case a suite is ever
/// wired up by hand instead.
///
/// The aggregate step is named exactly "run-test-zig" (no trailing hyphen), so
/// the prefix test excludes it without needing an allowlist.
fn assertGranularTestStepsAreIsolated(b: *std.Build) void {
    var visited: std.AutoHashMapUnmanaged(*Step, void) = .empty;
    defer visited.deinit(b.allocator);

    for (b.top_level_steps.keys(), b.top_level_steps.values()) |name, tls| {
        if (!std.mem.startsWith(u8, name, "run-test-zig-")) continue;

        visited.clearRetainingCapacity();
        var found: [4][]const u8 = undefined;
        var found_len: usize = 0;
        collectTestRuns(b, &tls.step, &visited, &found, &found_len);

        const expected_len = expectedGranularZigTestBinaries(name);
        if (found_len == expected_len) continue;

        if (found_len == 0) {
            std.debug.panic(
                "build.zig: step \"{s}\" runs no Zig test binary; granular test steps " ++
                    "must run exactly one unless they are an explicitly declared custom " ++
                    "executable-backed runner.",
                .{name},
            );
        } else if (expected_len == 0) {
            std.debug.panic(
                "build.zig: custom executable-backed step \"{s}\" unexpectedly also " ++
                    "runs {d} Zig test binaries (first: {s}); update its wiring or its " ++
                    "explicit declaration.",
                .{ name, found_len, found[0] },
            );
        } else {
            std.debug.panic(
                "build.zig: step \"{s}\" runs at least {d} test binaries ({s}, {s}, ...). " ++
                    "A granular run-test-zig-* step must run exactly one; wire the suite " ++
                    "through TestSuiteRegistry.register rather than handing the summary's " ++
                    "Step.Run to b.step().",
                .{ name, found_len, found[0], found[1] },
            );
        }
    }
}

/// Expected `Step.Compile` test producers beneath a granular test step.
///
/// The LSP integration suite is intentionally an ordinary executable: its own
/// process-pool harness discovers and runs the integration specs. Keeping that
/// exception explicit means a newly orphaned `run-test-zig-*` step cannot pass
/// configuration merely because it reaches zero Zig test binaries.
fn expectedGranularZigTestBinaries(name: []const u8) usize {
    if (std.mem.eql(u8, name, "run-test-zig-module-lsp_integration")) return 0;
    return 1;
}

/// Walks `step`'s transitive dependencies, recording the names of the test
/// binaries executed along the way. Stops recording at `found.len` names; the
/// caller only needs to know "more than one" and two names for its message.
fn collectTestRuns(
    b: *std.Build,
    step: *Step,
    visited: *std.AutoHashMapUnmanaged(*Step, void),
    found: *[4][]const u8,
    found_len: *usize,
) void {
    const gop = visited.getOrPut(b.allocator, step) catch @panic("OOM");
    if (gop.found_existing) return;

    if (step.tag == .run) {
        const run: *Step.Run = @fieldParentPtr("step", step);
        if (run.producer) |producer| {
            if (producer.kind.isTest() and found_len.* < found.len) {
                found[found_len.*] = producer.name;
                found_len.* += 1;
            }
        }
    }

    for (step.dependencies.items) |dep| collectTestRuns(b, dep, visited, found, found_len);
}

fn add_fuzz_target(
    b: *std.Build,
    fuzz: bool,
    build_afl: bool,
    use_system_afl: bool,
    vendored_afl: ?VendoredAfl,
    no_bin: bool,
    run_args: []const []const u8,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    roc_modules: modules.RocModules,
    compiled_builtins_module: *std.Build.Module,
    write_compiled_builtins: *Step.WriteFile,
    tracy: ?[]const u8,
    llvm_support: LlvmSupport,
    builtin_surface_table_module: *std.Build.Module,
    build_all_repro_step: *Step,
    name: []const u8,
) *Step.Compile {
    // Two lanes per target. The main lane (`fuzz-<name>`, `repro-<name>`)
    // compiles the fuzzed compiler ReleaseSafe for throughput. The Debug lane
    // (`fuzz-<name>-debug`, `repro-<name>-debug`) compiles it Debug, so every
    // `builtin.mode == .debug` cross-check (the ARC certifier, the LIR store
    // and Monotype identity checks, ...) runs and the developer-diagnostic
    // variables are honored. It is far slower per execution, so it is a second,
    // lower-volume lane, built only on request rather than by `zig build -Dfuzz`.
    const lanes = [_]FuzzLane{
        .{
            .suffix = "",
            // Work around instrumentation bugs on mac without giving up perf on linux.
            .fuzz_optimize = if (target.result.os.tag == .macos) .debug else .safe,
            .repro_optimize = optimize,
            .default_build = true,
        },
        .{ .suffix = "-debug", .fuzz_optimize = .debug, .repro_optimize = .debug, .default_build = false },
    };
    // The main lane's repro executable replays the checked-in corpus.
    const main_repro = addFuzzLane(b, fuzz, build_afl, use_system_afl, vendored_afl, no_bin, run_args, target, roc_modules, compiled_builtins_module, write_compiled_builtins, tracy, llvm_support, builtin_surface_table_module, build_all_repro_step, name, lanes[0]);
    for (lanes[1..]) |lane| {
        _ = addFuzzLane(b, fuzz, build_afl, use_system_afl, vendored_afl, no_bin, run_args, target, roc_modules, compiled_builtins_module, write_compiled_builtins, tracy, llvm_support, builtin_surface_table_module, build_all_repro_step, name, lane);
    }
    return main_repro;
}

/// One build of a fuzz target: the fuzz object's optimize mode and the names
/// its steps and executables get.
const FuzzLane = struct {
    /// Appended to `fuzz-<name>`, `repro-<name>` and their step names.
    suffix: []const u8,
    /// The optimize mode of the fuzzed code, in both the AFL++ executable and
    /// the repro executable.
    fuzz_optimize: OptimizeMode,
    /// The optimize mode of the repro executable's own command line driver.
    repro_optimize: OptimizeMode,
    /// Whether `zig build` and `zig build build-repro` install this lane's
    /// repro executable and `zig build -Dfuzz` its AFL++ executable. Otherwise
    /// only the lane's own `build-*` and `run-*` steps build them.
    default_build: bool,
};

fn addFuzzLane(
    b: *std.Build,
    fuzz: bool,
    build_afl: bool,
    use_system_afl: bool,
    vendored_afl: ?VendoredAfl,
    no_bin: bool,
    run_args: []const []const u8,
    target: ResolvedTarget,
    roc_modules: modules.RocModules,
    compiled_builtins_module: *std.Build.Module,
    write_compiled_builtins: *Step.WriteFile,
    tracy: ?[]const u8,
    llvm_support: LlvmSupport,
    builtin_surface_table_module: *std.Build.Module,
    build_all_repro_step: *Step,
    name: []const u8,
    lane: FuzzLane,
) *Step.Compile {
    const needs_llvm = std.mem.eql(u8, name, "eval-llvm");
    // We always include the repro scripts (no dependencies).
    // We only include the fuzzing scripts if `-Dfuzz` is set.
    const root_source_file = b.path(b.fmt("test/fuzzing/fuzz-{s}.zig", .{name}));
    const fuzz_obj = b.addObject(.{
        .name = b.fmt("{s}{s}_obj", .{ name, lane.suffix }),
        .root_module = b.createModule(.{
            .root_source_file = root_source_file,
            .target = target,
            .optimize = lane.fuzz_optimize,
        }),
    });
    configureBackend(fuzz_obj, target);
    // Required for fuzzing.
    fuzz_obj.root_module.link_libc = true;
    fuzz_obj.root_module.stack_check = false;
    // Enable coverage instrumentation for AFL++ when building fuzz targets.
    // Only the LLVM backend emits it: a Debug object built by Zig's
    // self-hosted backend would have no `__sancov_guards` section to link.
    if (fuzz and build_afl) {
        fuzz_obj.sanitize_coverage_trace_pc_guard = true;
        fuzz_obj.use_llvm = true;
    }

    roc_modules.addAll(fuzz_obj);
    fuzz_obj.root_module.addImport("compiled_builtins", compiled_builtins_module);
    fuzz_obj.root_module.addImport("lowering_policy", createLoweringPolicyModule(b, roc_modules));
    fuzz_obj.root_module.addImport("cli_install", createInstallModule(b, roc_modules));
    fuzz_obj.root_module.addImport("builtin_surface_table", builtin_surface_table_module);
    fuzz_obj.step.dependOn(&write_compiled_builtins.step);
    add_tracy(b, roc_modules.build_options, fuzz_obj, target, needs_llvm, tracy);

    const name_exe = b.fmt("fuzz-{s}{s}", .{ name, lane.suffix });
    const name_repro = b.fmt("repro-{s}{s}", .{ name, lane.suffix });
    const build_repro_step = b.step(b.fmt("build-repro-{s}{s}", .{ name, lane.suffix }), b.fmt("Build fuzz reproduction for {s}{s}", .{ name, lane.suffix }));
    const run_repro_step = b.step(b.fmt("run-repro-{s}{s}", .{ name, lane.suffix }), b.fmt("Run fuzz reproduction for {s}{s}", .{ name, lane.suffix }));
    const repro_exe = b.addExecutable(.{
        .name = name_repro,
        .root_module = b.createModule(.{
            .root_source_file = b.path("test/fuzzing/fuzz-repro.zig"),
            .target = target,
            .optimize = lane.repro_optimize,
            .link_libc = true,
        }),
    });
    repro_exe.root_module.addImport("shim_io", createShimIoModule(b));
    configureBackend(repro_exe, target);
    repro_exe.root_module.addImport("fuzz_test", fuzz_obj.root_module);
    repro_exe.root_module.addImport("build_options", roc_modules.build_options);
    if (needs_llvm) llvm_support.add(repro_exe);

    if (lane.default_build) {
        _ = install_and_run(b, no_bin, repro_exe, null, build_repro_step, run_repro_step, run_args);
        build_all_repro_step.dependOn(build_repro_step);
    } else {
        // Only this lane's own steps build it, so a plain `zig build` (and a
        // `-Dno-bin` check, which would type-check the same sources again)
        // does not compile another copy of the compiler per fuzz target.
        run_repro_step.dependOn(build_repro_step);
        if (no_bin) {
            build_repro_step.dependOn(&repro_exe.step);
        } else {
            const install_repro = b.addInstallArtifact(repro_exe, .{});
            build_repro_step.dependOn(&install_repro.step);
            const run_repro = b.addRunArtifact(repro_exe);
            run_repro.step.dependOn(&install_repro.step);
            if (run_args.len != 0) run_repro.addArgs(run_args);
            run_repro.addPassthruArgs();
            run_repro_step.dependOn(&run_repro.step);
        }
    }

    if (fuzz and build_afl and !no_bin) {
        const fuzz_step = b.step(b.fmt("build-fuzz-{s}{s}", .{ name, lane.suffix }), b.fmt("Build fuzz executable for {s}{s}", .{ name, lane.suffix }));
        if (lane.default_build) b.default_step.dependOn(fuzz_step);

        // Both paths link Zig's own pc-guard instrumentation against
        // afl-compiler-rt.o, so no afl-cc has to read Zig's LLVM bitcode
        // (distro AFL++ builds lag Zig's LLVM version). With system AFL++ on
        // Linux, the build requires the gnu ABI (`-Dtarget=native-native-gnu`)
        // so the distro's glibc afl-compiler-rt.o links.
        const fuzz_exe = if (use_system_afl)
            addSystemAflFuzzExe(b, target, lane.fuzz_optimize, fuzz_obj, llvm_support, needs_llvm) orelse return repro_exe
        else blk: {
            const afl = vendored_afl orelse return repro_exe;
            fuzz_step.dependOn(afl.tools);
            break :blk linkAflFuzzExe(b, target, lane.fuzz_optimize, afl.afl_kit, afl.compiler_rt, fuzz_obj, llvm_support, needs_llvm);
        };
        const install_fuzz = b.addInstallBinFile(fuzz_exe, name_exe);
        fuzz_step.dependOn(&install_fuzz.step);
        if (lane.default_build) b.getInstallStep().dependOn(&install_fuzz.step);
    }
    return repro_exe;
}

/// AFL++ built from source (`-Dsystem-afl=false`), so fuzzing needs neither
/// AFL++ nor LLVM installed on the system.
///
/// AFL++'s compiler wrapper and LLVM passes are not built: Zig instruments
/// the fuzz objects itself, so the fuzz executables need only AFL++'s runtime
/// (`afl-compiler-rt`), which is plain C. Building the passes would require a
/// system LLVM whose version could read the bitcode of the Zig in use.
const VendoredAfl = struct {
    afl_kit: *std.Build.Dependency,
    compiler_rt: std.Build.LazyPath,
    /// Installs `afl-fuzz` and the other AFL++ command line tools to
    /// `zig-out/AFLplusplus/bin`.
    tools: *Step,
};

/// Returns null until the lazy AFL++ dependencies have been fetched.
fn addVendoredAfl(b: *std.Build, target: ResolvedTarget) ?VendoredAfl {
    const afl_kit = b.lazyDependency("afl_kit", .{}) orelse return null;
    const afl_src = b.lazyDependency("afl_plusplus", .{}) orelse return null;

    // Compiled as AFL++'s GNUmakefile.llvm compiles afl-compiler-rt.o.
    const compiler_rt = b.addObject(.{
        .name = "afl-compiler-rt",
        .root_module = b.createModule(.{
            .target = target,
            .optimize = .fast,
            .pic = true,
            .link_libc = true,
        }),
    });
    compiler_rt.root_module.addCSourceFile(.{
        .file = afl_src.path("instrumentation/afl-compiler-rt.o.c"),
        .flags = &.{ "-Wno-unused-result", "-Wno-pointer-sign" },
    });
    compiler_rt.root_module.addIncludePath(afl_src.path("include"));
    compiler_rt.root_module.addIncludePath(afl_src.path("instrumentation"));

    // The musl release ships these tools alongside the fuzzers. Using the
    // host ABI on a glibc runner would make the bundle depend on its loader.
    const tool_target = if (target.result.abi.isMusl()) target else hostToolTarget(b, .fast);

    // The tools' sources and flags follow AFL++'s GNUmakefile (without Python and zlib).
    const tools = b.step("build-afl-tools", "Build the AFL++ command line tools into zig-out/AFLplusplus/bin");
    const bin_dir = "AFLplusplus/bin";
    const tool_flags: []const []const u8 = &.{
        "-Wno-pointer-sign",
        "-Wno-variadic-macros",
        "-Wno-pointer-arith",
        "-Wno-shift-count-overflow",
        "-fno-sanitize=undefined",
        // The install prefix is not known while configuring, so no install
        // paths are compiled in: the tools find their helpers next to
        // themselves or through `AFL_PATH`, as AFL++ documents.
        "-DAFL_PATH=\"\"",
        "-DBIN_PATH=\"\"",
        "-DDOC_PATH=\"\"",
    };
    const common_sources: []const []const u8 = &.{ "afl-common.c", "afl-sharedmem.c", "afl-forkserver.c", "afl-performance.c" };
    const fuzz_sources: []const []const u8 = &.{
        "afl-fuzz.c",       "afl-fuzz-bitmap.c",   "afl-fuzz-cmplog.c", "afl-fuzz-extras.c",
        "afl-fuzz-init.c",  "afl-fuzz-mutators.c", "afl-fuzz-one.c",    "afl-fuzz-python.c",
        "afl-fuzz-queue.c", "afl-fuzz-redqueen.c", "afl-fuzz-run.c",    "afl-fuzz-skipdet.c",
        "afl-fuzz-state.c", "afl-fuzz-stats.c",    "afl-fuzz-statsd.c", "hashmap.c",
    };
    const ToolSpec = struct { name: []const u8, sources: []const []const u8 };
    const tool_specs = [_]ToolSpec{
        .{ .name = "afl-fuzz", .sources = fuzz_sources },
        .{ .name = "afl-showmap", .sources = &.{ "afl-showmap.c", "afl-fuzz-mutators.c", "afl-fuzz-python.c" } },
        .{ .name = "afl-tmin", .sources = &.{"afl-tmin.c"} },
        .{ .name = "afl-analyze", .sources = &.{"afl-analyze.c"} },
    };
    for (tool_specs) |spec| {
        const tool = b.addExecutable(.{
            .name = spec.name,
            .root_module = b.createModule(.{
                .target = tool_target,
                .optimize = .fast,
                .link_libc = true,
            }),
        });
        tool.root_module.addCSourceFiles(.{ .root = afl_src.path("src"), .files = spec.sources, .flags = tool_flags });
        tool.root_module.addCSourceFiles(.{ .root = afl_src.path("src"), .files = common_sources, .flags = tool_flags });
        tool.root_module.addIncludePath(afl_src.path("include"));
        tool.root_module.linkSystemLibrary("m", .{});
        const install_tool = b.addInstallArtifact(tool, .{ .dest_dir = .{ .override = .{ .custom = bin_dir } } });
        tools.dependOn(&install_tool.step);
    }

    return .{
        .afl_kit = afl_kit,
        .compiler_rt = compiler_rt.getEmittedBin(),
        .tools = tools,
    };
}

fn addSystemAflFuzzExe(
    b: *std.Build,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    fuzz_obj: *Step.Compile,
    llvm_support: LlvmSupport,
    needs_llvm: bool,
) ?std.Build.LazyPath {
    const afl_kit = b.lazyDependency("afl_kit", .{}) orelse return null;
    const afl_cc = b.findProgram(.{ .names = &.{"afl-cc"} }) orelse @panic("Could not find 'afl-cc', which is required to build");
    const afl_bin_dir = std.fs.path.dirname(afl_cc) orelse @panic("Could not determine afl-cc directory");
    const afl_compiler_rt = std.Build.LazyPath{ .cwd_relative = b.pathJoin(&.{ afl_bin_dir, "..", "lib", "afl", "afl-compiler-rt.o" }) };

    return linkAflFuzzExe(b, target, optimize, afl_kit, afl_compiler_rt, fuzz_obj, llvm_support, needs_llvm);
}

/// Links a fuzz executable from the fuzz object, instrumented by Zig with
/// `sanitize_coverage_trace_pc_guard`, AFL++'s runtime, and afl-kit's
/// `afl.c` driver.
fn linkAflFuzzExe(
    b: *std.Build,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    afl_kit: *std.Build.Dependency,
    afl_compiler_rt: std.Build.LazyPath,
    fuzz_obj: *Step.Compile,
    llvm_support: LlvmSupport,
    needs_llvm: bool,
) std.Build.LazyPath {
    fuzz_obj.root_module.fuzz = true;
    fuzz_obj.root_module.link_libc = true;
    fuzz_obj.sanitize_coverage_trace_pc_guard = true;

    const exe = b.addExecutable(.{
        .name = fuzz_obj.name,
        .root_module = b.createModule(.{
            .target = target,
            .optimize = optimize,
            .link_libc = true,
        }),
    });
    configureBackend(exe, target);
    exe.root_module.addCSourceFile(.{
        .file = afl_kit.path("afl.c"),
        .flags = &.{},
    });
    exe.root_module.addObject(fuzz_obj);
    exe.root_module.addObjectFile(afl_compiler_rt);
    if (needs_llvm) {
        llvm_support.addLink(exe);
        exe.bundle_ubsan_rt = true;
    }

    return exe.getEmittedBin();
}

/// Debug-info settings for every object `roc` embeds and links into the
/// programs it builds (builtins, compiler-rt carriers, shims,
/// default-platform runtimes). They are fixed rather than taken from
/// `-Dstrip` or `-Dtracy-callstack`, because emitting debug info changes
/// LLVM's instruction selection: following the compiler's own debug
/// configuration would make the machine code of every program `roc` builds
/// depend on how `roc` itself was built.
const program_object_strip = true;
const program_object_omit_frame_pointer: ?bool = null;

/// Every native object Roc links into programs carries asynchronous unwind
/// tables, so unwinders, debuggers and profilers walk through its frames at
/// any instruction: Zig's default leaves them out on some targets, such as
/// Linux without libc. WebAssembly has no unwind tables.
fn programObjectUnwindTables(target: ResolvedTarget) ?std.builtin.UnwindTables {
    return if (target.result.cpu.arch.isWasm()) null else .async;
}

/// Choose the backend of a native object Roc links into programs: LLVM,
/// whatever the compiler's own build mode. Zig's self-hosted backends leave
/// out a stripped object's unwind tables, and a program object is both
/// stripped and required to carry them (`programObjectUnwindTables`).
/// A test executable that links the machine-code shim links it as a host's
/// link does, with LLD: the shim imports its process's unwinder weakly
/// (`FrameRegistration`), and LLD resolves a weak import nothing defines to
/// null, where Zig's self-hosted ELF linker rejects it.
fn linkShimLikeHost(step: *Step.Compile, target: ResolvedTarget) void {
    if (target.result.ofmt != .elf) return;
    step.use_llvm = true;
    step.use_lld = true;
}

fn configureProgramObject(step: *Step.Compile, target: ResolvedTarget) void {
    configureBackend(step, target);
    if (!target.result.cpu.arch.isWasm()) step.use_llvm = true;
}

/// How an object made from Zig's compiler-rt is compiled.
const CompilerRtOptions = struct {
    target: ResolvedTarget,
    optimize: OptimizeMode,
    strip: ?bool,
    omit_frame_pointer: ?bool = null,
    unwind_tables: ?std.builtin.UnwindTables = null,
    single_threaded: ?bool = null,
};

/// Zig's compiler-rt as a position-independent root module. Every object that
/// carries compiler-rt's C memory routines is built from this module.
fn compilerRtModule(b: *std.Build, options: CompilerRtOptions) *std.Build.Module {
    return b.createModule(.{
        .root_source_file = std.Build.LazyPath.zig_lib.path(b, "compiler_rt.zig"),
        .target = options.target,
        .optimize = options.optimize,
        .strip = options.strip,
        .omit_frame_pointer = options.omit_frame_pointer,
        .unwind_tables = options.unwind_tables,
        .single_threaded = options.single_threaded,
        .pic = true,
        // As in Zig's own compiler-rt build. Without it, LLVM turns the loop in
        // `memcpy` into a call to `memcpy`, which overflows the stack on large copies.
        .no_builtin = true,
    });
}

/// A default platform's runtime object for `target`, with or without the
/// process entry point.
fn addDefaultPlatformObject(
    b: *std.Build,
    roc_modules: modules.RocModules,
    name: []const u8,
    root_source: std.Build.LazyPath,
    target: ResolvedTarget,
    include_process_entrypoint: bool,
) *Step.Compile {
    const obj = b.addObject(.{
        .name = name,
        .root_module = b.createModule(.{
            .root_source_file = root_source,
            .target = target,
            .optimize = .fast,
            .strip = program_object_strip,
            .omit_frame_pointer = false,
            .unwind_tables = programObjectUnwindTables(target),
            .pic = true,
            .single_threaded = true,
            .stack_check = false,
            .link_libc = false,
        }),
    });
    const root = obj.root_module;
    root.addImport("roc_str_view", roc_modules.roc_str_view);
    root.addImport("roc_args", roc_modules.roc_args);
    root.addImport("raw_pages", roc_modules.raw_pages);
    root.addImport("memory_fault", roc_modules.memory_fault);
    root.addImport("shim_symbols", roc_modules.shim_symbols);
    root.addImport("shim_io", createShimIoModule(b));
    root.addImport("arm32_floor_check", b.createModule(.{
        .root_source_file = b.path("src/target/arm32_floor_check.zig"),
    }));
    root.addImport("proc_record", roc_modules.proc_record);
    root.addImport("eh_frame", roc_modules.eh_frame);
    root.addImport("static_pie", b.createModule(.{
        .root_source_file = b.path("src/builtins/static_pie.zig"),
    }));
    const options = b.addOptions();
    options.addOption(bool, "include_process_entrypoint", include_process_entrypoint);
    root.addOptions("default_platform_options", options);
    obj.bundle_compiler_rt = false;
    obj.link_function_sections = true;
    obj.link_data_sections = true;
    configureProgramObject(obj, target);
    return obj;
}

/// The builtins object the evaluator merges into the wasm modules it compiles
/// for `target`, as a module exposing its bytes.
fn addEvalWasmRuntimeModules(
    b: *std.Build,
    roc_modules: modules.RocModules,
    target: ResolvedTarget,
    name: []const u8,
    optimize: OptimizeMode,
) struct { builtins: *std.Build.Module } {
    const builtins_obj = addBuiltinsObject(b, roc_modules, b.fmt("roc_builtins_{s}_eval", .{name}), "src/builtins/static_lib.zig", target, optimize, false, false);

    const compiler_rt_obj = b.addObject(.{
        .name = b.fmt("compiler_rt_{s}_eval", .{name}),
        .root_module = compilerRtModule(b, .{
            .target = target,
            .optimize = optimize,
            .strip = program_object_strip,
            .omit_frame_pointer = program_object_omit_frame_pointer,
        }),
    });
    compiler_rt_obj.bundle_compiler_rt = false;
    configureBackend(compiler_rt_obj, target);

    const link_builtins = b.addSystemCommand(&.{ b.graph.zig_exe, "wasm-ld", "-r" });
    link_builtins.addArg("-o");
    const merged_builtins = link_builtins.addOutputFileArg("roc_builtins.o");
    link_builtins.addFileArg(builtins_obj.getEmittedBin());
    link_builtins.addFileArg(compiler_rt_obj.getEmittedBin());

    // The Boxy runtime a `.boxy` program's module merges next to the
    // builtins, whose compiler-rt it shares.
    const boxy_runtime_obj = addBoxyRuntimeObject(b, roc_modules, b.fmt("roc_boxy_runtime_{s}_eval", .{name}), "src/boxy_runtime/static_lib.zig", target, false);

    const builtins_files = b.addWriteFiles();
    _ = builtins_files.addCopyFile(merged_builtins, "roc_builtins.o");
    _ = builtins_files.addCopyFile(boxy_runtime_obj.getEmittedBin(), "roc_boxy_runtime.o");
    const builtins_module = b.createModule(.{
        .root_source_file = builtins_files.add(b.fmt("{s}_builtins.zig", .{name}),
            \\pub const bytes = @embedFile("roc_builtins.o");
            \\pub const boxy_runtime_bytes = @embedFile("roc_boxy_runtime.o");
            \\
        ),
    });
    return .{ .builtins = builtins_module };
}

/// Whether a shim for `target` carries the private libcall runtime
/// (src/machine_code_shim/compiler_rt.zig) for the 64-bit arithmetic its
/// 32-bit code generation calls.
fn shimNeedsPrivateCompilerRt(target: ResolvedTarget) bool {
    return target.result.os.tag == .linux and
        (target.result.cpu.arch == .x86 or target.result.cpu.arch.isArm());
}

/// Give a shim archive its compiler-private support (`addShimPrivateImports`),
/// bound locally inside the shim. A shim never bundles the complete
/// compiler-rt object: its broad set of weak definitions can participate in
/// platform symbol resolution, and COFF rejects duplicate definitions of
/// memcpy and the integer/float libcalls outright.
///
/// On 32-bit Arm a shim has no unwind tables: they name EHABI personality
/// routines, which the platform would have to define. No exception can cross a
/// shim there anyway: a run image's frames are not registered with an unwinder,
/// and the interpreter's hosted-call trampoline has no unwind entry.
fn addShimPrivateRuntime(b: *std.Build, shim_lib: *Step.Compile, target: ResolvedTarget) void {
    addShimPrivateImports(b, shim_lib, target);
    shim_lib.bundle_compiler_rt = false;
    if (target.result.os.tag == .linux and target.result.cpu.arch.isArm()) {
        shim_lib.root_module.unwind_tables = .none;
    }
}

/// Import into `shim` (a shim archive or its unit tests, for `target`) the
/// shim's compiler-private support: the stack probe and, on the targets
/// `shimNeedsPrivateCompilerRt` names, the libcall runtime.
fn addShimPrivateImports(b: *std.Build, shim: *Step.Compile, target: ResolvedTarget) void {
    shim.root_module.addImport("shim_stack_probe", b.createModule(.{
        .root_source_file = b.path("src/shim_stack_probe.zig"),
    }));
    if (shimNeedsPrivateCompilerRt(target)) {
        // Reuse the toolchain's arithmetic and AAPCS implementations without
        // importing its public compiler-rt root (which exports every helper).
        const private_rt = b.addWriteFiles();
        const root = private_rt.addCopyFile(b.path("src/machine_code_shim/compiler_rt.zig"), "compiler_rt.zig");
        for ([_][]const u8{
            "int.zig",             "udivmod.zig",             "arm.zig",
            "udivmodsi4_test.zig", "udivmoddi4_test.zig",     "udivmodti4_test.zig",
            "divti3_test.zig",     "modti3_test.zig",         "float_from_int.zig",
            "int_from_float.zig",  "float_from_int_test.zig", "int_from_float_test.zig",
            "comparef.zig",        "comparesf2_test.zig",     "comparedf2_test.zig",
            "extendf.zig",         "extendf_test.zig",        "truncf.zig",
            "truncf_test.zig",
        }) |file| {
            _ = private_rt.addCopyFile(std.Build.LazyPath.zig_lib.path(b, b.pathJoin(&.{ "compiler_rt", file })), b.pathJoin(&.{ "compiler_rt", file }));
        }
        shim.root_module.addImport("private_compiler_rt", b.createModule(.{
            .root_source_file = root,
            .target = target,
            .optimize = .fast,
        }));
    }
}

/// The LIR interpreter shim archive `roc` embeds for `target`.
fn addInterpreterShimLib(
    b: *std.Build,
    roc_modules: modules.RocModules,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    shim_host_abi_module: *std.Build.Module,
    compiled_builtins_module: *std.Build.Module,
    write_compiled_builtins: *Step.WriteFile,
) *Step.Compile {
    // Fully static and without libc, like the machine-code shim: it reaches
    // the platform only through the symbols `archive_check.zig` permits.
    const interpreter_shim_lib = b.addLibrary(.{
        .name = "roc_interpreter_shim",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/interpreter_shim/main.zig"),
            .target = target,
            .optimize = optimize,
            .strip = program_object_strip,
            .omit_frame_pointer = program_object_omit_frame_pointer,
            .unwind_tables = programObjectUnwindTables(target),
            .pic = true, // Enable Position Independent Code for PIE compatibility
        }),
        .linkage = .static,
    });
    configureProgramObject(interpreter_shim_lib, target);
    // Keep compiler-only modules out of this runtime archive. In particular,
    // bundle links libc through zstd even when its source is never imported.
    interpreter_shim_lib.root_module.addImport("base", roc_modules.base);
    interpreter_shim_lib.root_module.addImport("builtins", roc_modules.builtins);
    interpreter_shim_lib.root_module.addImport("eval", roc_modules.eval);
    interpreter_shim_lib.root_module.addImport("ipc", roc_modules.ipc);
    interpreter_shim_lib.root_module.addImport("layout", roc_modules.layout);
    interpreter_shim_lib.root_module.addImport("lir", roc_modules.lir);
    if (target.result.os.tag == .linux) interpreter_shim_lib.root_module.link_libc = false;
    interpreter_shim_lib.root_module.addImport("vendor_parse_float", roc_modules.vendor_parse_float);
    interpreter_shim_lib.root_module.addImport("vendor_ryu", roc_modules.vendor_ryu);
    interpreter_shim_lib.root_module.addImport("shim_io", createShimIoModule(b));
    interpreter_shim_lib.root_module.addImport("shim_host_abi", shim_host_abi_module);
    // Add compiled builtins module for loading builtin types
    interpreter_shim_lib.root_module.addImport("compiled_builtins", compiled_builtins_module);
    interpreter_shim_lib.step.dependOn(&write_compiled_builtins.step);
    addShimPrivateRuntime(b, interpreter_shim_lib, target);

    return interpreter_shim_lib;
}

/// The run shim uses builtin function addresses directly. It must not link the
/// exported builtins payload used by compiled object output: those exports would
/// expose compiler internals to the platform linker.
fn addMachineCodeShimLib(
    b: *std.Build,
    roc_modules: modules.RocModules,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    shim_host_abi_module: *std.Build.Module,
    compiled_builtins_module: *std.Build.Module,
    write_compiled_builtins: *Step.WriteFile,
) *Step.Compile {
    const machine_code_shim_lib = b.addLibrary(.{
        .name = "roc_machine_code_shim",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/machine_code_shim/main.zig"),
            .target = target,
            .optimize = optimize,
            .strip = program_object_strip,
            .omit_frame_pointer = program_object_omit_frame_pointer,
            .unwind_tables = programObjectUnwindTables(target),
            .pic = true,
        }),
        .linkage = .static,
    });
    configureProgramObject(machine_code_shim_lib, target);
    addMachineCodeShimImports(b, roc_modules, machine_code_shim_lib, shim_host_abi_module, compiled_builtins_module, write_compiled_builtins);
    addShimPrivateRuntime(b, machine_code_shim_lib, target);
    // Linux IO uses direct syscalls. Do not pull Zig's libc-dependent IO
    // implementation into the archive. Codegen's C memory/math libcalls are
    // declared separately by the archive's target ABI contract.
    if (target.result.os.tag == .linux) machine_code_shim_lib.root_module.link_libc = false;

    return machine_code_shim_lib;
}

/// Import into `shim` (the machine-code shim archive or its unit tests) only
/// the modules the shim actually imports, other than its compiler-private
/// support (`addShimPrivateImports`). The full compiler module set would put
/// libc in the shim's dependency graph (the bundle module links zstd), and `link_libc` is
/// resolved over the whole graph regardless of which modules are reachable
/// from the root source file. Built for another target, that set would also
/// link the build host's zstd.
fn addMachineCodeShimImports(
    b: *std.Build,
    roc_modules: modules.RocModules,
    shim: *Step.Compile,
    shim_host_abi_module: *std.Build.Module,
    compiled_builtins_module: *std.Build.Module,
    write_compiled_builtins: *Step.WriteFile,
) void {
    shim.root_module.addImport("base", roc_modules.base);
    shim.root_module.addImport("backend", roc_modules.backend);
    shim.root_module.addImport("builtins", roc_modules.builtins);
    // The machine-code runtime does not need the interpreter's assembly
    // trampoline. Keep the same Zig dependencies without attaching that
    // unrelated globally-exported assembly object to the archive.
    const shim_eval = b.createModule(.{ .root_source_file = b.path("src/eval/mod.zig") });
    var eval_imports = roc_modules.eval.import_table.iterator();
    while (eval_imports.next()) |entry| shim_eval.addImport(entry.key_ptr.*, entry.value_ptr.*);
    shim.root_module.addImport("eval", shim_eval);
    shim.root_module.addImport("ipc", roc_modules.ipc);
    shim.root_module.addImport("sljmp", roc_modules.sljmp);
    shim.root_module.addImport("lir", roc_modules.lir);
    shim.root_module.addImport("vendor_parse_float", roc_modules.vendor_parse_float);
    shim.root_module.addImport("vendor_ryu", roc_modules.vendor_ryu);
    shim.root_module.addImport("shim_io", createShimIoModule(b));
    shim.root_module.addImport("shim_host_abi", shim_host_abi_module);
    shim.root_module.addImport("compiled_builtins", compiled_builtins_module);
    shim.step.dependOn(&write_compiled_builtins.step);
}

/// Link the checked archive against a platform that owns colliding compiler-rt
/// names. This verifies actual relocation closure, not just symbol spelling.
fn addMachineCodeShimLinkCheck(
    b: *std.Build,
    roc_modules: modules.RocModules,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    archive: std.Build.LazyPath,
) *Step.Compile {
    const host = b.addObject(.{
        .name = "machine_code_shim_link_host",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/machine_code_shim/test_host.zig"),
            .target = target,
            .optimize = optimize,
        }),
    });
    host.root_module.addImport("builtins", roc_modules.builtins);
    configureBackend(host, target);
    const options = b.addOptions();
    options.addOption(bool, "is_interpreter", false);
    const consumer = b.addTest(.{
        .name = "machine_code_shim_checked_link",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/machine_code_shim/boundary_link_test.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
        }),
    });
    configureBackend(consumer, target);
    linkShimLikeHost(consumer, target);
    consumer.root_module.addImport("builtins", roc_modules.builtins);
    consumer.root_module.addOptions("boundary_test_options", options);
    consumer.root_module.addObject(host);
    consumer.root_module.addObjectFile(archive);
    consumer.root_module.addCSourceFile(.{ .file = b.path("src/machine_code_shim/test/compiler_rt_collisions.c") });
    // Keep every shim relocation live, even if this minimal host does not call
    // the image loader. The deliberately poisoned platform helpers are link
    // fixtures, not a runnable test runtime.
    consumer.link_gc_sections = false;
    _ = consumer.getEmittedBin();
    return consumer;
}

/// The `shim_io` module: the shims' std.Io, and the `page_size_max` every root
/// built for the target sets.
fn createShimIoModule(b: *std.Build) *std.Build.Module {
    return b.createModule(.{ .root_source_file = b.path("src/shim_io.zig") });
}

/// The `shim_host_abi` module the shims and their tests import.
fn createShimHostAbiModule(b: *std.Build, roc_modules: modules.RocModules) *std.Build.Module {
    const shim_host_abi_module = b.createModule(.{
        .root_source_file = b.path("src/shim_host_abi.zig"),
    });
    shim_host_abi_module.addImport("builtins", roc_modules.builtins);
    shim_host_abi_module.addImport("roc_args", roc_modules.roc_args);
    return shim_host_abi_module;
}

/// The machine-code shim's unit tests, for `target`, linked with the
/// builtins object `builtins_obj` and the test host object `test_host`
/// (`addMachineCodeShimTestHost`).
fn addMachineCodeShimTest(
    b: *std.Build,
    roc_modules: modules.RocModules,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    shim_host_abi_module: *std.Build.Module,
    compiled_builtins_module: *std.Build.Module,
    write_compiled_builtins: *Step.WriteFile,
    builtins_obj: *Step.Compile,
    test_host: *Step.Compile,
    filters: []const []const u8,
) *Step.Compile {
    const machine_code_shim_test = b.addTest(.{
        .name = "machine_code_shim",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/machine_code_shim/main.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
        }),
        .filters = filters,
    });
    configureBackend(machine_code_shim_test, target);
    linkShimLikeHost(machine_code_shim_test, target);
    addMachineCodeShimImports(b, roc_modules, machine_code_shim_test, shim_host_abi_module, compiled_builtins_module, write_compiled_builtins);
    addShimPrivateImports(b, machine_code_shim_test, target);
    machine_code_shim_test.root_module.addObjectFile(builtins_obj.getEmittedBin());
    machine_code_shim_test.root_module.addObject(test_host);
    machine_code_shim_test.bundle_compiler_rt = true;
    return machine_code_shim_test;
}

/// The host object the machine-code shim's unit tests and boundary link tests
/// link against, for `target`.
fn addMachineCodeShimTestHost(b: *std.Build, roc_modules: modules.RocModules, target: ResolvedTarget, optimize: OptimizeMode) *Step.Compile {
    const test_host = b.addObject(.{
        .name = "machine_code_shim_test_host",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/machine_code_shim/test_host.zig"),
            .target = target,
            .optimize = optimize,
        }),
    });
    configureBackend(test_host, target);
    test_host.root_module.addImport("builtins", roc_modules.builtins);
    return test_host;
}

const MainExeResult = struct {
    exe: *Step.Compile,
    machine_code_shim_test: ?*Step.Compile,
    machine_code_shim_archive_check: ?*Step,
    boundary_link_tests: [2]?*Step.Compile,
    machine_code_shim_archive_test: ?*Step.Compile,
    archive_member_names_test: ?*Step.Compile,
};

/// LLVM bitcode of `obj` for a later LLVM pipeline to optimize. Never also request
/// `obj`'s object file: Zig would then write this bitcode after code generation,
/// whose stack coloring merges allocas in the IR but leaves their lifetime markers,
/// and optimizing that again miscompiles it.
fn bitcodeWithoutObject(obj: *Step.Compile) std.Build.LazyPath {
    return obj.getEmittedLlvmBc();
}

/// LLVM bitcode for `src/builtins/sha256_rounds_lib.zig` compiled for `query`,
/// whose CPU features select the SHA-256 rounds the payload defines.
fn addSha256RoundsBitcode(b: *std.Build, comptime rounds_name: []const u8, query: std.Target.Query) std.Build.LazyPath {
    const obj = b.addObject(.{
        .name = "roc_sha256_" ++ rounds_name ++ "_bc",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/builtins/sha256_rounds_lib.zig"),
            .target = b.resolveTargetQuery(query),
            .optimize = .fast,
            .strip = true,
            .pic = true,
            .single_threaded = true,
        }),
    });
    obj.root_module.omit_frame_pointer = true;
    obj.root_module.stack_check = false;
    obj.use_llvm = true;
    obj.bundle_compiler_rt = false;
    return bitcodeWithoutObject(obj);
}

/// LLVM bitcode for `src/builtins/utf8_kernel_lib.zig` compiled for `query`,
/// whose CPU features select the UTF-8 validation kernel the payload defines.
fn addUtf8KernelBitcode(b: *std.Build, comptime kernel_name: []const u8, query: std.Target.Query) std.Build.LazyPath {
    const obj = b.addObject(.{
        .name = "roc_utf8_" ++ kernel_name ++ "_bc",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/builtins/utf8_kernel_lib.zig"),
            .target = b.resolveTargetQuery(query),
            .optimize = .fast,
            .strip = true,
            .pic = true,
            .single_threaded = true,
        }),
    });
    obj.root_module.omit_frame_pointer = true;
    obj.root_module.stack_check = false;
    obj.use_llvm = true;
    obj.bundle_compiler_rt = false;
    return bitcodeWithoutObject(obj);
}

/// LLVM bitcode for src/builtins/llvm_private_runtime.zig compiled for
/// `runtime_target` at the lowest CPU level that target names, so one runtime
/// serves every CPU level of the target.
fn addLlvmPrivateRuntimeBitcode(b: *std.Build, runtime_target: roc_target.RocTarget) std.Build.LazyPath {
    const lowest_cpu_target = runtime_target.baselineCpuTarget() orelse runtime_target;
    const resolved = b.resolveTargetQuery(lowest_cpu_target.llvmTargetQuery());
    const compiler_rt_module = compilerRtModule(b, .{
        .target = resolved,
        .optimize = .fast,
        .strip = true,
        .single_threaded = true,
    });
    const obj = b.addObject(.{
        .name = b.fmt("roc_llvm_private_runtime_{s}", .{@tagName(runtime_target)}),
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/builtins/llvm_private_runtime.zig"),
            .target = resolved,
            .optimize = .fast,
            .strip = true,
            .pic = true,
            .single_threaded = true,
            .no_builtin = true,
            .imports = &.{.{ .name = "compiler_rt", .module = compiler_rt_module }},
        }),
    });
    obj.root_module.stack_check = false;
    obj.root_module.link_libc = false;
    obj.use_llvm = true;
    obj.bundle_compiler_rt = false;
    return bitcodeWithoutObject(obj);
}

/// Run the wasm static-lib test runner on one built app as part of `step`.
fn addWasmStaticLibRun(
    b: *std.Build,
    wasm_test_exe: *Step.Compile,
    wasm: std.Build.LazyPath,
    args: []const []const u8,
    runner_step: *Step,
    step: *Step,
) void {
    const run = b.addRunArtifact(wasm_test_exe);
    run.addArg("--wasm-path");
    run.addFileArg(wasm);
    run.addArgs(args);
    run.step.dependOn(runner_step);
    step.dependOn(&run.step);
}

/// Give a builtins root module the minimal imports it compiles against: a
/// no-op tracy stub (so host_abi.zig can `@import("tracy")` without the real
/// tracy module, which requires build_options), the vendored float
/// formatters, and shim I/O.
fn addBuiltinsImports(b: *std.Build, roc_modules: modules.RocModules, module: *std.Build.Module) void {
    module.addImport("tracy", b.createModule(.{ .root_source_file = b.path("src/builtins/tracy_stub.zig") }));
    module.addImport("vendor_parse_float", roc_modules.vendor_parse_float);
    module.addImport("vendor_ryu", roc_modules.vendor_ryu);
    module.addImport("shim_io", createShimIoModule(b));
}

/// A builtins object compiled from `root_source_file`.
///
/// The object is position-independent, except for a wasm stack-checked twin
/// (`wasm_stack_checks`), which names `__stack_low` by a direct data-symbol
/// relocation for the same reason the Boxy runtime's twin does (see
/// `addBoxyRuntimeObject`).
fn addBuiltinsObject(
    b: *std.Build,
    roc_modules: modules.RocModules,
    name: []const u8,
    root_source_file: []const u8,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    bundle_compiler_rt: bool,
    wasm_stack_checks: bool,
) *Step.Compile {
    std.debug.assert(!wasm_stack_checks or target.result.cpu.arch == .wasm32);
    const obj = b.addObject(.{
        .name = name,
        .root_module = b.createModule(.{
            .root_source_file = b.path(root_source_file),
            .target = target,
            .optimize = optimize,
            .strip = program_object_strip,
            .omit_frame_pointer = program_object_omit_frame_pointer,
            .unwind_tables = programObjectUnwindTables(target),
            // Linked into programs, which define no stack probe for a Debug
            // build's large frames to call.
            .stack_check = false,
            .pic = !wasm_stack_checks,
        }),
    });
    addBuiltinsImports(b, roc_modules, obj.root_module);
    obj.bundle_compiler_rt = bundle_compiler_rt;
    // One section per function and datum, so a program's link keeps only
    // the builtins it reaches.
    obj.link_function_sections = true;
    obj.link_data_sections = true;
    configureProgramObject(obj, target);
    return obj;
}

/// The Boxy runtime object: the `roc_desc_*` entry points over the builtins,
/// reaching the host through the runtime symbols
/// (`src/boxy_runtime/static_lib.zig`). It gets its own builtins module
/// instance with the minimal builtins imports, as the builtins objects do.
///
/// The object is position-independent, so it can join a shared-library link
/// and a wasm archive a platform links as a shared module. The one exception
/// is a wasm stack-checked twin (`wasm_stack_checks`), which names
/// `__stack_low` by a direct data-symbol relocation: that relocated
/// `i32.const` is how its bound reaches the stack room analysis
/// (`StackRoom.fillCheckRooms`).
fn addBoxyRuntimeObject(
    b: *std.Build,
    roc_modules: modules.RocModules,
    name: []const u8,
    root_source_file: []const u8,
    target: ResolvedTarget,
    wasm_stack_checks: bool,
) *Step.Compile {
    std.debug.assert(!wasm_stack_checks or target.result.cpu.arch == .wasm32);
    const builtins_module = b.createModule(.{ .root_source_file = b.path("src/builtins/mod.zig") });
    addBuiltinsImports(b, roc_modules, builtins_module);
    builtins_module.addImport("roc_str_view", roc_modules.roc_str_view);
    const shape_module = b.createModule(.{ .root_source_file = b.path("src/layout/shape.zig") });
    const value_rules_module = b.createModule(.{ .root_source_file = b.path("src/postcheck/value_rules/mod.zig") });
    const runtime_module = b.createModule(.{ .root_source_file = b.path("src/boxy_runtime/mod.zig") });
    runtime_module.addImport("builtins", builtins_module);
    runtime_module.addImport("layout_shape", shape_module);
    value_rules_module.addImport("builtins", builtins_module);
    runtime_module.addImport("value_rules", value_rules_module);
    const obj = b.addObject(.{
        .name = name,
        .root_module = b.createModule(.{
            .root_source_file = b.path(root_source_file),
            .target = target,
            .optimize = .ReleaseFast,
            .strip = program_object_strip,
            .omit_frame_pointer = program_object_omit_frame_pointer,
            .unwind_tables = programObjectUnwindTables(target),
            .pic = !wasm_stack_checks,
        }),
    });
    obj.root_module.addImport("builtins", builtins_module);
    obj.root_module.addImport("boxy_runtime", runtime_module);
    obj.root_module.addImport("shim_io", createShimIoModule(b));
    // A -nostdlib executable links it next to the extern builtins object,
    // which supplies compiler-rt; nothing there defines the stack
    // protector's symbols. A `roc app.roc` run links it without the extern
    // builtins object, so on 32-bit Arm the object carries its own
    // compiler-rt. That copy supplies division (the CPU floor has no divide
    // instruction) and the memory routines. Its helpers are weak and
    // hidden, so a link that also has the extern builtins object keeps one
    // of each. Its empty unwind personality routines are not used
    // (`runtimeObjectBin`).
    obj.root_module.stack_protector = false;
    obj.bundle_compiler_rt = target.result.cpu.arch == .arm;
    // One section per function and datum, so a program's link keeps only
    // the runtime it reaches.
    obj.link_function_sections = true;
    obj.link_data_sections = true;
    configureProgramObject(obj, target);
    return obj;
}

/// Compile one builtins bitcode payload for the LLVM backend to link.
/// `link_libc` is left at the build system's default when null.
fn addBuiltinsBitcode(
    b: *std.Build,
    roc_modules: modules.RocModules,
    comptime suffix: []const u8,
    root_source_file: []const u8,
    target: ResolvedTarget,
    link_libc: ?bool,
) std.Build.LazyPath {
    const obj = b.addObject(.{
        .name = "roc_builtins" ++ suffix,
        .root_module = b.createModule(.{
            .root_source_file = b.path(root_source_file),
            .target = target,
            .optimize = .fast,
            .strip = true,
            .pic = true,
            .single_threaded = true,
        }),
    });
    addBuiltinsImports(b, roc_modules, obj.root_module);
    obj.root_module.omit_frame_pointer = true;
    obj.root_module.stack_check = false;
    if (link_libc) |link| obj.root_module.link_libc = link;
    obj.use_llvm = true;
    obj.bundle_compiler_rt = false;
    return bitcodeWithoutObject(obj);
}

/// Embedded LLVM builtin and kernel bitcode modules. When `host_only_target`
/// is given, only bitcode matching that host's pointer width and architecture
/// is compiled and embedded; excluded payloads are marked unavailable via
/// comptime flags (`has_32bit`, `has_64bit`, `has_x86`, `has_aarch64`, `has_wasm`).
fn addLlvmEmbeddedModule(
    b: *std.Build,
    roc_modules: modules.RocModules,
    host_only_target: ?ResolvedTarget,
) struct { files: *Step.WriteFile, module: *std.Build.Module } {
    const has_64bit = host_only_target == null or host_only_target.?.result.ptrBitWidth() == 64;
    const has_32bit = host_only_target == null or host_only_target.?.result.ptrBitWidth() == 32;
    const has_x86 = host_only_target == null or host_only_target.?.result.cpu.arch == .x86_64;
    const has_aarch64 = host_only_target == null or host_only_target.?.result.cpu.arch == .aarch64;
    const has_wasm = host_only_target == null or host_only_target.?.result.cpu.arch.isWasm();

    const files = b.addWriteFiles();
    var source: std.ArrayList(u8) = .empty;

    source.print(
        b.allocator,
        \\pub const has_32bit: bool = {any};
        \\pub const has_64bit: bool = {any};
        \\pub const has_x86: bool = {any};
        \\pub const has_aarch64: bool = {any};
        \\pub const has_wasm: bool = {any};
        \\
    ,
        .{ has_32bit, has_64bit, has_x86, has_aarch64, has_wasm },
    ) catch @panic("OOM");

    if (has_64bit) {
        const builtins64_target = b.resolveTargetQuery(.{ .cpu_arch = .wasm64, .os_tag = .freestanding, .abi = .none });
        _ = files.addCopyFile(addBuiltinsBitcode(b, roc_modules, "64_bc", "src/builtins/static_lib.zig", builtins64_target, false), "builtins64.bc");
        _ = files.addCopyFile(addBuiltinsBitcode(b, roc_modules, "64_core_bc", "src/builtins/static_lib_core.zig", builtins64_target, false), "builtins64_core.bc");
        _ = files.addCopyFile(addBuiltinsBitcode(b, roc_modules, "64_extern_bc", "src/builtins/extern_static_lib.zig", builtins64_target, null), "builtins64_extern.bc");
        _ = files.addCopyFile(addBuiltinsBitcode(b, roc_modules, "64_core_extern_bc", "src/builtins/extern_static_lib_core.zig", builtins64_target, null), "builtins64_core_extern.bc");
        _ = files.addCopyFile(addSha256RoundsBitcode(b, "portable", .{ .cpu_arch = .wasm64, .os_tag = .freestanding, .abi = .none }), "sha256_portable.bc");
        _ = files.addCopyFile(addUtf8KernelBitcode(b, "dfa", .{ .cpu_arch = .wasm64, .os_tag = .freestanding, .abi = .none }), "utf8_dfa.bc");
        source.appendSlice(b.allocator,
            \\pub const builtins64_bc = @embedFile("builtins64.bc");
            \\pub const builtins64_core_bc = @embedFile("builtins64_core.bc");
            \\pub const builtins64_extern_bc = @embedFile("builtins64_extern.bc");
            \\pub const builtins64_core_extern_bc = @embedFile("builtins64_core_extern.bc");
            \\pub const sha256_portable_bc = @embedFile("sha256_portable.bc");
            \\pub const utf8_dfa_bc = @embedFile("utf8_dfa.bc");
            \\pub const builtins_bc = builtins64_bc;
            \\
        ) catch @panic("OOM");

        if (has_x86) {
            const sha256_x86_sha_bc_file = addSha256RoundsBitcode(b, "x86_sha", x86_sha: {
                var query: std.Target.Query = .{ .cpu_arch = .x86_64, .os_tag = .freestanding, .abi = .none, .cpu_model = .baseline };
                query.cpu_features_add.addFeature(@backingInt(std.Target.x86.Feature.sha));
                query.cpu_features_add.addFeature(@backingInt(std.Target.x86.Feature.ssse3));
                break :x86_sha query;
            });
            const utf8_x86_ssse3_bc_file = addUtf8KernelBitcode(b, "x86_ssse3", x86_ssse3: {
                var query: std.Target.Query = .{ .cpu_arch = .x86_64, .os_tag = .freestanding, .abi = .none, .cpu_model = .baseline };
                query.cpu_features_add.addFeature(@backingInt(std.Target.x86.Feature.ssse3));
                break :x86_ssse3 query;
            });
            _ = files.addCopyFile(sha256_x86_sha_bc_file, "sha256_x86_sha.bc");
            _ = files.addCopyFile(utf8_x86_ssse3_bc_file, "utf8_x86_ssse3.bc");
            source.appendSlice(b.allocator,
                \\pub const sha256_x86_sha_bc = @embedFile("sha256_x86_sha.bc");
                \\pub const utf8_x86_ssse3_bc = @embedFile("utf8_x86_ssse3.bc");
                \\
            ) catch @panic("OOM");
        } else {
            source.appendSlice(b.allocator,
                \\pub const sha256_x86_sha_bc: []const u8 = "";
                \\pub const utf8_x86_ssse3_bc: []const u8 = "";
                \\
            ) catch @panic("OOM");
        }

        if (has_aarch64) {
            const sha256_aarch64_sha2_bc_file = addSha256RoundsBitcode(b, "aarch64_sha2", aarch64_sha2: {
                var query: std.Target.Query = .{ .cpu_arch = .aarch64, .os_tag = .freestanding, .abi = .none, .cpu_model = .baseline };
                query.cpu_features_add.addFeature(@backingInt(std.Target.aarch64.Feature.sha2));
                break :aarch64_sha2 query;
            });
            const utf8_aarch64_neon_bc_file = addUtf8KernelBitcode(b, "aarch64_neon", .{ .cpu_arch = .aarch64, .os_tag = .freestanding, .abi = .none, .cpu_model = .baseline });
            _ = files.addCopyFile(sha256_aarch64_sha2_bc_file, "sha256_aarch64_sha2.bc");
            _ = files.addCopyFile(utf8_aarch64_neon_bc_file, "utf8_aarch64_neon.bc");
            source.appendSlice(b.allocator,
                \\pub const sha256_aarch64_sha2_bc = @embedFile("sha256_aarch64_sha2.bc");
                \\pub const utf8_aarch64_neon_bc = @embedFile("utf8_aarch64_neon.bc");
                \\
            ) catch @panic("OOM");
        } else {
            source.appendSlice(b.allocator,
                \\pub const sha256_aarch64_sha2_bc: []const u8 = "";
                \\pub const utf8_aarch64_neon_bc: []const u8 = "";
                \\
            ) catch @panic("OOM");
        }
    } else {
        source.appendSlice(b.allocator,
            \\pub const builtins64_bc: []const u8 = "";
            \\pub const builtins64_core_bc: []const u8 = "";
            \\pub const builtins64_extern_bc: []const u8 = "";
            \\pub const builtins64_core_extern_bc: []const u8 = "";
            \\pub const sha256_portable_bc: []const u8 = "";
            \\pub const sha256_x86_sha_bc: []const u8 = "";
            \\pub const sha256_aarch64_sha2_bc: []const u8 = "";
            \\pub const utf8_dfa_bc: []const u8 = "";
            \\pub const utf8_x86_ssse3_bc: []const u8 = "";
            \\pub const utf8_aarch64_neon_bc: []const u8 = "";
            \\pub const builtins_bc: []const u8 = "";
            \\
        ) catch @panic("OOM");
    }

    if (has_32bit) {
        const builtins32_target = b.resolveTargetQuery(.{ .cpu_arch = .wasm32, .os_tag = .freestanding, .abi = .none });
        _ = files.addCopyFile(addBuiltinsBitcode(b, roc_modules, "32_bc", "src/builtins/llvm32_static_lib.zig", builtins32_target, null), "builtins32.bc");
        _ = files.addCopyFile(addBuiltinsBitcode(b, roc_modules, "32_core_bc", "src/builtins/llvm32_static_lib_core.zig", builtins32_target, null), "builtins32_core.bc");
        _ = files.addCopyFile(addBuiltinsBitcode(b, roc_modules, "32_extern_bc", "src/builtins/llvm32_extern_static_lib.zig", builtins32_target, null), "builtins32_extern.bc");
        _ = files.addCopyFile(addBuiltinsBitcode(b, roc_modules, "32_core_extern_bc", "src/builtins/llvm32_extern_static_lib_core.zig", builtins32_target, null), "builtins32_core_extern.bc");
        // Linked instead of the two above when a wasm platform reserves low memory
        // (see src/builtins/stack_guard.zig).
        _ = files.addCopyFile(addBuiltinsBitcode(b, roc_modules, "32_extern_stack_checked_bc", "src/builtins/llvm32_extern_static_lib_stack_checked.zig", builtins32_target, null), "builtins32_extern_stack_checked.bc");
        _ = files.addCopyFile(addBuiltinsBitcode(b, roc_modules, "32_core_extern_stack_checked_bc", "src/builtins/llvm32_extern_static_lib_core_stack_checked.zig", builtins32_target, null), "builtins32_core_extern_stack_checked.bc");
        _ = files.addCopyFile(addUtf8KernelBitcode(b, "dfa32", roc_target.RocTarget.wasm32v1.llvmTargetQuery()), "utf8_dfa32.bc");
        source.appendSlice(b.allocator,
            \\pub const builtins32_bc = @embedFile("builtins32.bc");
            \\pub const builtins32_core_bc = @embedFile("builtins32_core.bc");
            \\pub const builtins32_extern_bc = @embedFile("builtins32_extern.bc");
            \\pub const builtins32_core_extern_bc = @embedFile("builtins32_core_extern.bc");
            \\pub const builtins32_extern_stack_checked_bc = @embedFile("builtins32_extern_stack_checked.bc");
            \\pub const builtins32_core_extern_stack_checked_bc = @embedFile("builtins32_core_extern_stack_checked.bc");
            \\pub const utf8_dfa32_bc = @embedFile("utf8_dfa32.bc");
            \\
        ) catch @panic("OOM");
        if (has_wasm) {
            _ = files.addCopyFile(addUtf8KernelBitcode(b, "wasm_simd128", roc_target.RocTarget.wasm32.llvmTargetQuery()), "utf8_wasm_simd128.bc");
            source.appendSlice(b.allocator, "pub const utf8_wasm_simd128_bc = @embedFile(\"utf8_wasm_simd128.bc\");\n") catch @panic("OOM");
        } else {
            source.appendSlice(b.allocator, "pub const utf8_wasm_simd128_bc: []const u8 = \"\";\n") catch @panic("OOM");
        }
    } else {
        source.appendSlice(b.allocator,
            \\pub const builtins32_bc: []const u8 = "";
            \\pub const builtins32_core_bc: []const u8 = "";
            \\pub const builtins32_extern_bc: []const u8 = "";
            \\pub const builtins32_core_extern_bc: []const u8 = "";
            \\pub const builtins32_extern_stack_checked_bc: []const u8 = "";
            \\pub const builtins32_core_extern_stack_checked_bc: []const u8 = "";
            \\pub const utf8_dfa32_bc: []const u8 = "";
            \\pub const utf8_wasm_simd128_bc: []const u8 = "";
            \\
        ) catch @panic("OOM");
    }

    const mod = b.createModule(.{
        .root_source_file = files.add("llvm_embedded.zig", source.items),
    });
    return .{ .files = files, .module = mod };
}

/// The private runtime every native LLVM object links, one per target that
/// `llvmPrivateRuntimeTarget` names. When `host_only_target` is given, only
/// targets matching that host OS and architecture are built and embedded.
fn addLlvmPrivateRuntimesModule(
    b: *std.Build,
    roc_modules: modules.RocModules,
    host_only_target: ?ResolvedTarget,
) *std.Build.Module {
    const files = b.addWriteFiles();
    var entries: std.ArrayList(u8) = .empty;
    for (std.enums.values(roc_target.RocTarget)) |runtime_target| {
        if (runtime_target.llvmPrivateRuntimeTarget() != runtime_target) continue;
        if (host_only_target) |host| {
            if (runtime_target.toOsTag() != host.result.os.tag or runtime_target.toCpuArch() != host.result.cpu.arch) {
                continue;
            }
        }
        const file_name = b.fmt("private_runtime_{s}.bc", .{@tagName(runtime_target)});
        _ = files.addCopyFile(addLlvmPrivateRuntimeBitcode(b, runtime_target), file_name);
        entries.print(b.allocator, "    .{{ .target = .{s}, .bitcode = @embedFile(\"{s}\") }},\n", .{ @tagName(runtime_target), file_name }) catch @panic("OOM");
    }
    const source = b.fmt(
        \\pub const PrivateRuntime = struct {{ target: @import("roc_target").RocTarget, bitcode: []const u8 }};
        \\pub const private_runtimes = [_]PrivateRuntime{{
        \\{s}}};
        \\
    , .{entries.items});
    return b.createModule(.{
        .root_source_file = files.add("llvm_private_runtimes.zig", source),
        .imports = &.{.{ .name = "roc_target", .module = roc_modules.roc_target }},
    });
}

fn addMainExe(
    b: *std.Build,
    roc_modules: modules.RocModules,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    strip: bool,
    omit_frame_pointer: ?bool,
    dependency_source: DependencySource,
    tracy: ?[]const u8,
    zstd: *Dependency,
    compiled_builtins_module: *std.Build.Module,
    write_compiled_builtins: *Step.WriteFile,
    llvm_codegen_module: *std.Build.Module,
    flag_enable_tracy: ?[]const u8,
    test_filters: []const []const u8,
    add_machine_code_shim_test: bool,
    host_only: bool,
    valgrind_support: ?bool,
) ?MainExeResult {
    const exe = b.addExecutable(.{
        .name = "roc",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/cli/main.zig"),
            .target = target,
            .optimize = optimize,
            .strip = strip,
            .omit_frame_pointer = omit_frame_pointer,
            .link_libc = true,
            .valgrind = valgrind_support,
        }),
    });
    const embedded_assets = b.addWriteFiles();
    // The in-process interpreter (used by `--opt=interpreter`) recurses Zig stack
    // frames per Roc call. With Zig 0.16 codegen frame sizes, the Windows 1 MiB
    // default reserve isn't enough—recursion-heavy Roc programs trip our
    // SetUnhandledExceptionFilter stack-overflow handler before the interpreter
    // can catch the overflow itself. Reserve 64 MiB to match eval-test-runner.
    exe.stack_size = stack_budget.roc_stack_size;
    const use_dynamic_llvm_deps = canUseDynamicLlvmDeps(target, optimize, host_only, dependency_source);
    // Every library roc links statically needs no run-path entry (and macOS's
    // dyld export strip rejects them). Dynamic Linux host-only debug builds use
    // explicit `$ORIGIN`-relative rpaths to locate `libroc_llvm_deps.so`.
    exe.each_lib_rpath = false;
    splitCompilerSections(exe);
    configureBackend(exe, target);
    // libc's startup code is built for the CPU floor, so an arm32 Linux `roc`
    // starts at the floor check instead, which then runs libc's `_start`.
    if (target.result.cpu.arch == .arm and target.result.os.tag == .linux) {
        exe.entry = .{ .symbol_name = roc_target.arm32_floor_check.roc_entry_symbol };
    }
    exe.root_module.addImport("llvm_codegen", llvm_codegen_module);
    exe.root_module.addImport("compiler_identity", roc_modules.compiler_identity);
    exe.root_module.addImport("shim_io", createShimIoModule(b));
    modules.linkWatchPlatformLibs(exe, target);

    // Create builtins object file at build time with minimal dependencies.
    // This is a plain .o (not a .a archive) since we don't bundle compiler_rt here
    // (compiler_rt is bundled in the shim instead). Using .o avoids ar archive format
    // issues and is simpler since we pass it directly to the linker.
    const builtins_target = withoutSha256Floor(b, target);
    // This RocOps-ABI object is not linked into built executables (the dev
    // backend links the extern-ABI object below, the LLVM backend merges
    // builtins into the app object), so it does not need compiler-rt.
    const builtins_obj = addBuiltinsObject(b, roc_modules, "roc_builtins", "src/builtins/static_lib.zig", builtins_target, optimize, false, false);

    // Extern-symbol-mode builtins object: same builtins, but host operations
    // go through linker-resolved symbols (the symbol ABI) instead of RocOps.
    // Bundle compiler-rt so the float math builtins are self-contained. Zig
    // lowers @sqrt/@sin/@cos/@floor/@trunc/@log/@exp (used by acos, asin, sin,
    // cos, pow, ...) to libm libcalls (sqrt, sin, floor, ...) that are not
    // otherwise present when the dev backend links this object into a -nostdlib
    // executable. compiler-rt provides them as weak symbols, and the final
    // link's --gc-sections drops the unused ones. macOS is excluded: it always
    // links -lSystem (which provides libm) and `-fcompiler-rt` for a macOS
    // target crashes the Zig compiler under the build server (--listen).
    const builtins_extern_obj = addBuiltinsObject(b, roc_modules, "roc_builtins_extern", "src/builtins/extern_static_lib.zig", builtins_target, optimize, target.result.os.tag != .macos, false);
    var bti_objects: BtiObjects = .{ .b = b, .dependency_source = dependency_source };

    const shim_host_abi_module = createShimHostAbiModule(b, roc_modules);

    // Build-time only: validate the exact shim archives that will be installed
    // and embedded. This executable is never linked into Roc or a user's program.
    const archive_checker = b.addExecutable(.{
        .name = "shim_archive_check",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/machine_code_shim/archive_check.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
        }),
    });
    archive_checker.root_module.addAnonymousImport("shim_symbols", .{
        .root_source_file = b.path("src/builtins/shim_symbols.zig"),
    });
    configureBackend(archive_checker, b.graph.host);

    const interpreter_shim_lib = addInterpreterShimLib(b, roc_modules, target, optimize, shim_host_abi_module, compiled_builtins_module, write_compiled_builtins);
    // Add tracy support (required by parse/can/check modules). The archive
    // `bti_objects` makes reads the module graph, so it is complete here.
    add_tracy(b, roc_modules.build_options, interpreter_shim_lib, b.graph.host, false, flag_enable_tracy);
    const interpreter_shim_archive = bti_objects.archive(interpreter_shim_lib);
    // The link inputs `roc` embeds are digested once here (see
    // src/build/embedded_digests.zig), so `roc run` never rehashes them.
    //
    // Debug: hashing those inputs (about 35 MB) takes 0.6 s this way and 0.1 s
    // as a ReleaseFast build, less than the optimized build added in compile
    // time.
    const embedded_digests_tool = b.addExecutable(.{
        .name = "embedded_digests",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/embedded_digests.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
        }),
    });
    configureBackend(embedded_digests_tool, b.graph.host);
    const embedded_digests = b.addRunArtifact(embedded_digests_tool);
    const support_image_tool = b.addExecutable(.{
        .name = "support_image",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/support_image.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
            .imports = &.{.{ .name = "UnitImage", .module = b.createModule(.{
                .root_source_file = b.path("src/backend/dev/UnitImage.zig"),
                .target = hostToolTarget(b, .debug),
                .optimize = .debug,
            }) }},
        }),
    });
    const embedded_digests_source = embedded_digests.addOutputFileArg("embedded_digests.zig");
    const interpreter_shim_filename = if (target.result.os.tag == .windows) "roc_interpreter_shim.lib" else "libroc_interpreter_shim.a";
    // A Tracy build links the profiler's C++ client into this archive (see
    // `add_tracy` above), with its own globals and C++ runtime dependency.
    // That build is for profiling and never ships, so the shipped symbol
    // contract checks every other build's archive.
    const check_interpreter_archive: ?*Step.Run = if (flag_enable_tracy == null) blk: {
        const check = b.addRunArtifact(archive_checker);
        check.addArg("interpreter");
        check.addArg(@tagName(target.result.os.tag));
        check.addFileArg(interpreter_shim_archive);
        break :blk check;
    } else null;
    const checked_interpreter_shim = if (check_interpreter_archive) |check|
        check.addOutputFileArg(interpreter_shim_filename)
    else
        interpreter_shim_archive;
    // `roc` embeds the archive, so strip its member names first.
    const bare_interpreter_shim = bareArchiveMemberNames(b, target.result.os.tag, checked_interpreter_shim, interpreter_shim_filename);
    embedded_digests.addArg("interpreter_shim");
    embedded_digests.addFileArg(bare_interpreter_shim);
    // Install shim library to the output directory for the primary `roc` build.
    if (add_machine_code_shim_test) {
        const install_interpreter_shim = b.addInstallLibFile(bare_interpreter_shim, interpreter_shim_filename);
        b.getInstallStep().dependOn(&install_interpreter_shim.step);
    }
    // Copy the shim library to the src/ directory for embedding as binary data
    // This is because @embedFile happens at compile time and needs the file to exist already
    // and zig doesn't permit embedding files from directories outside the source tree.
    const copy_interpreter_shim = embedded_assets;
    _ = copy_interpreter_shim.addCopyFile(bare_interpreter_shim, b.pathJoin(&.{ "", interpreter_shim_filename }));

    const machine_code_shim_lib = addMachineCodeShimLib(b, roc_modules, target, optimize, shim_host_abi_module, compiled_builtins_module, write_compiled_builtins);

    var machine_code_shim_test_for_registry: ?*Step.Compile = null;
    var machine_code_shim_archive_check_for_registry: ?*Step = null;
    var boundary_link_tests: [2]?*Step.Compile = .{ null, null };
    var machine_code_shim_archive_test_for_registry: ?*Step.Compile = null;
    var archive_member_names_test_for_registry: ?*Step.Compile = null;
    if (add_machine_code_shim_test) {
        const machine_code_shim_test_host = addMachineCodeShimTestHost(b, roc_modules, target, optimize);
        const machine_code_shim_test = addMachineCodeShimTest(b, roc_modules, target, optimize, shim_host_abi_module, compiled_builtins_module, write_compiled_builtins, builtins_obj, machine_code_shim_test_host, test_filters);
        add_tracy(b, roc_modules.build_options, machine_code_shim_test, b.graph.host, false, flag_enable_tracy);
        machine_code_shim_test_for_registry = machine_code_shim_test;

        const boundary_link_step = b.step("run-test-shim-boundary-link", "Link canonical host symbols through both real shim archives");
        for ([_]*Step.Compile{ machine_code_shim_lib, interpreter_shim_lib }, 0..) |shim_lib, index| {
            const options = b.addOptions();
            options.addOption(bool, "is_interpreter", index == 1);
            const boundary_link_test = b.addTest(.{
                .name = if (index == 0) "machine-code-boundary-link" else "interpreter-boundary-link",
                .root_module = b.createModule(.{
                    .root_source_file = b.path("src/machine_code_shim/boundary_link_test.zig"),
                    .target = target,
                    .optimize = optimize,
                }),
            });
            configureBackend(boundary_link_test, target);
            linkShimLikeHost(boundary_link_test, target);
            boundary_link_test.root_module.addImport("builtins", roc_modules.builtins);
            boundary_link_test.root_module.addOptions("boundary_test_options", options);
            boundary_link_test.root_module.addObject(machine_code_shim_test_host);
            boundary_link_test.root_module.linkLibrary(shim_lib);
            const run_boundary_link_test = b.addRunArtifact(boundary_link_test);
            boundary_link_step.dependOn(&run_boundary_link_test.step);
            boundary_link_tests[index] = boundary_link_test;
        }
    }

    const check_archive = b.addRunArtifact(archive_checker);
    check_archive.addArg("machine_code");
    check_archive.addArg(@tagName(target.result.os.tag));
    check_archive.addFileArg(bti_objects.archive(machine_code_shim_lib));
    const machine_code_shim_filename = if (target.result.os.tag == .windows) "roc_machine_code_shim.lib" else "libroc_machine_code_shim.a";
    const checked_machine_code_shim = check_archive.addOutputFileArg(machine_code_shim_filename);
    machine_code_shim_archive_check_for_registry = &check_archive.step;
    if (add_machine_code_shim_test) {
        const selected_check = b.step("check-selected-machine-code-shim", "Check the selected target's shim symbol contract");
        selected_check.dependOn(&check_archive.step);
        if (check_interpreter_archive) |check| selected_check.dependOn(&check.step);
        if (target.result.os.tag == .linux and
            (target.result.cpu.arch == .x86 or target.result.cpu.arch.isArm()))
        {
            const link_check = addMachineCodeShimLinkCheck(b, roc_modules, target, optimize, checked_machine_code_shim);
            selected_check.dependOn(&link_check.step);
        }
    }
    const bare_machine_code_shim = bareArchiveMemberNames(b, target.result.os.tag, checked_machine_code_shim, machine_code_shim_filename);
    embedded_digests.addArg("machine_code_shim");
    embedded_digests.addFileArg(bare_machine_code_shim);

    // Cross-check every shipped native ABI from any developer host. No target
    // executable is run: the host checker reads each target's object format.
    if (add_machine_code_shim_test) {
        const checks = b.step("check-machine-code-shim-targets", "Check all shipped shim symbol contracts");
        checks.dependOn(&check_archive.step);
        if (check_interpreter_archive) |check| checks.dependOn(&check.step);
        const queries = [_]std.Target.Query{
            .{ .cpu_arch = .x86, .os_tag = .linux, .abi = .musl },
            .{ .cpu_arch = .arm, .os_tag = .linux, .abi = .musleabihf },
            .{ .cpu_arch = .x86_64, .os_tag = .linux, .abi = .musl },
            .{ .cpu_arch = .aarch64, .os_tag = .linux, .abi = .musl },
            .{ .cpu_arch = .x86_64, .os_tag = .linux, .abi = .gnu },
            .{ .cpu_arch = .aarch64, .os_tag = .linux, .abi = .gnu },
            .{ .cpu_arch = .x86_64, .os_tag = .macos },
            .{ .cpu_arch = .aarch64, .os_tag = .macos },
            .{ .cpu_arch = .x86_64, .os_tag = .windows, .abi = .gnu },
            .{ .cpu_arch = .aarch64, .os_tag = .windows, .abi = .gnu },
            .{ .cpu_arch = .x86_64, .os_tag = .windows, .abi = .msvc },
            .{ .cpu_arch = .aarch64, .os_tag = .windows, .abi = .msvc },
        };
        for (queries) |query| {
            const cross_target = b.resolveTargetQuery(query);
            if (target.result.cpu.arch == cross_target.result.cpu.arch and
                target.result.os.tag == cross_target.result.os.tag and
                target.result.abi == cross_target.result.abi) continue;
            // The interpreter shim ships for the targets `roc` itself runs on:
            // the 64-bit ones and 32-bit Arm. It computes type digests, so its
            // target carries the CPU floor every Roc compiler target has.
            if (cross_target.result.cpu.arch == .x86_64 or cross_target.result.cpu.arch == .aarch64 or cross_target.result.cpu.arch.isArm()) {
                const cross_interpreter_shim = addInterpreterShimLib(b, roc_modules, withSha256Floor(b, cross_target, optimize), optimize, shim_host_abi_module, compiled_builtins_module, write_compiled_builtins);
                const check_cross_interpreter = b.addRunArtifact(archive_checker);
                check_cross_interpreter.addArg("interpreter");
                check_cross_interpreter.addArg(@tagName(cross_target.result.os.tag));
                check_cross_interpreter.addFileArg(bti_objects.archive(cross_interpreter_shim));
                _ = check_cross_interpreter.addOutputFileArg(if (cross_target.result.os.tag == .windows) "roc_interpreter_shim.lib" else "libroc_interpreter_shim.a");
                checks.dependOn(&check_cross_interpreter.step);
            }
            const cross_shim = addMachineCodeShimLib(b, roc_modules, cross_target, optimize, shim_host_abi_module, compiled_builtins_module, write_compiled_builtins);
            const check_cross = b.addRunArtifact(archive_checker);
            check_cross.addArg("machine_code");
            check_cross.addArg(@tagName(cross_target.result.os.tag));
            check_cross.addFileArg(bti_objects.archive(cross_shim));
            const checked_cross = check_cross.addOutputFileArg(if (cross_target.result.os.tag == .windows) "roc_machine_code_shim.lib" else "libroc_machine_code_shim.a");
            checks.dependOn(&check_cross.step);
            if (cross_target.result.os.tag == .linux and
                (cross_target.result.cpu.arch == .x86 or cross_target.result.cpu.arch.isArm()))
            {
                const link_check = addMachineCodeShimLinkCheck(b, roc_modules, cross_target, optimize, checked_cross);
                checks.dependOn(&link_check.step);
            }
        }
        // Link real COFF consumers with deliberate platform/private collisions.
        // Both target ABIs must accept the prepared archive and its rebuilt index.
        for ([_]std.Target.Cpu.Arch{ .x86_64, .aarch64 }) |arch| {
            const fixture_target = b.resolveTargetQuery(.{ .cpu_arch = arch, .os_tag = .windows, .abi = .msvc });
            const fixture = b.addLibrary(.{
                .name = "shim_contract_fixture",
                .linkage = .static,
                .root_module = b.createModule(.{ .target = fixture_target, .optimize = .debug, .link_libc = false }),
            });
            fixture.root_module.addCSourceFile(.{ .file = b.path("src/machine_code_shim/test/private_symbols.c") });
            fixture.bundle_compiler_rt = false;
            const prepare_fixture = b.addRunArtifact(archive_checker);
            prepare_fixture.addArg("machine_code");
            prepare_fixture.addArg("windows");
            prepare_fixture.addFileArg(fixture.getEmittedBin());
            const prepared_fixture = prepare_fixture.addOutputFileArg("shim.lib");
            const consumer = b.addExecutable(.{
                .name = "shim_contract_consumer",
                .root_module = b.createModule(.{ .target = fixture_target, .optimize = .debug, .link_libc = false }),
            });
            consumer.root_module.addCSourceFile(.{ .file = b.path("src/machine_code_shim/test/private_symbols_host.c") });
            consumer.root_module.addObjectFile(prepared_fixture);
            consumer.bundle_compiler_rt = false;
            consumer.entry = .{ .symbol_name = "mainCRTStartup" };
            consumer.subsystem = .console;
            checks.dependOn(&consumer.step);
            if (b.graph.host.result.os.tag == .windows and b.graph.host.result.cpu.arch == arch) {
                const run_consumer = b.addRunArtifact(consumer);
                checks.dependOn(&run_consumer.step);
            }
        }
        // Both tools are Debug builds, so their tests are too.
        const checker_tests = b.addTest(.{
            .name = "machine_code_shim_archive",
            .root_module = b.createModule(.{
                .root_source_file = b.path("src/machine_code_shim/archive_check.zig"),
                .target = hostToolTarget(b, .debug),
                .optimize = .debug,
                .imports = &.{.{ .name = "shim_symbols", .module = roc_modules.shim_symbols }},
            }),
            .filters = test_filters,
        });
        machine_code_shim_archive_test_for_registry = checker_tests;
        const archive_member_names_tests = b.addTest(.{
            .name = "archive_member_names",
            .root_module = b.createModule(.{
                .root_source_file = b.path("src/build/archive_member_names.zig"),
                .target = hostToolTarget(b, .debug),
                .optimize = .debug,
            }),
            .filters = test_filters,
        });
        archive_member_names_test_for_registry = archive_member_names_tests;
        configureBackend(archive_member_names_tests, b.graph.host);
        const run_archive_member_names_tests = b.addRunArtifact(archive_member_names_tests);
        checks.dependOn(&run_archive_member_names_tests.step);
        configureBackend(checker_tests, b.graph.host);
        const run_checker_tests = b.addRunArtifact(checker_tests);
        checks.dependOn(&run_checker_tests.step);
        machine_code_shim_archive_check_for_registry = checks;
    }

    if (add_machine_code_shim_test) {
        const install_machine_code_shim = b.addInstallLibFile(bare_machine_code_shim, machine_code_shim_filename);
        b.getInstallStep().dependOn(&install_machine_code_shim.step);
    }

    const copy_machine_code_shim = embedded_assets;
    _ = copy_machine_code_shim.addCopyFile(bare_machine_code_shim, b.pathJoin(&.{ "", machine_code_shim_filename }));

    // Copy builtins object for the host target for embedding into CLI
    // This is used by `roc build --opt=dev` to link the app object with builtins
    const copy_builtins = embedded_assets;
    const host_builtins_filename = if (target.result.os.tag == .windows) "roc_builtins.obj" else "roc_builtins.o";
    _ = copy_builtins.addCopyFile(builtins_obj.getEmittedBin(), b.pathJoin(&.{ "", host_builtins_filename }));

    const copy_builtins_extern = embedded_assets;
    const host_builtins_extern_filename = if (target.result.os.tag == .windows) "roc_builtins_extern.obj" else "roc_builtins_extern.o";
    const builtins_extern_bin = runtimeObjectBin(b, builtins_extern_obj, bti_objects.bin(builtins_extern_obj));
    _ = copy_builtins_extern.addCopyFile(builtins_extern_bin, b.pathJoin(&.{ "", host_builtins_extern_filename }));
    embedded_digests.addArg("builtins_extern_native");
    embedded_digests.addFileArg(builtins_extern_bin);

    // The Boxy runtime object a `--specialize=no` program compiled by the
    // dev backend links next to the builtins.
    const boxy_runtime_native_obj = addBoxyRuntimeObject(b, roc_modules, "roc_boxy_runtime_native", "src/boxy_runtime/static_lib.zig", builtins_target, false);
    const host_boxy_runtime_filename = if (target.result.os.tag == .windows) "roc_boxy_runtime.obj" else "roc_boxy_runtime.o";
    const boxy_runtime_native_bin = runtimeObjectBin(b, boxy_runtime_native_obj, bti_objects.bin(boxy_runtime_native_obj));
    _ = embedded_assets.addCopyFile(boxy_runtime_native_bin, b.pathJoin(&.{ "", host_boxy_runtime_filename }));
    embedded_digests.addArg("boxy_runtime_native");
    embedded_digests.addFileArg(boxy_runtime_native_bin);

    // Dev objects for every target in `dev_object_targets`, each compiled for
    // its target's CPU contract. `roc build --opt=dev --target=X` links them
    // into the app. When `host_only` is set (`zig build roc-debug`), only the
    // targets matching the compiler's own OS and architecture are built and
    // embedded. The interpreter shim is built only for the native host target
    // above.
    for (dev_object_targets) |dev_target| {
        if (host_only and (dev_target.toOsTag() != target.result.os.tag or dev_target.toCpuArch() != target.result.cpu.arch)) {
            continue;
        }
        const cross_target: CrossTarget = .{ .name = @tagName(dev_target), .query = dev_target.llvmTargetQuery() };
        const cross_resolved_target = b.resolveTargetQuery(cross_target.query);
        // The extern-ABI builtins object (linked by `roc build --opt=dev`)
        // must carry compiler-rt so its float math libcalls (sqrt, sin,
        // floor, ...) resolve into the -nostdlib executable. Excluded: wasm32
        // (gets compiler-rt via the dedicated merged object below) and macOS
        // (resolves them against -lSystem at the final link). The former BSD
        // compiler-rt exclusion is unnecessary with Zig 0.17: both the minimal
        // build-runner IPC repro and Roc's actual extern builtins compile for
        // FreeBSD, OpenBSD, and NetBSD with compiler-rt bundled.
        const cross_is_wasm = cross_target.query.cpu_arch == .wasm32;
        const cross_is_macos = cross_target.query.os_tag == .macos;
        const cross_bundle_compiler_rt = !cross_is_wasm and !cross_is_macos;
        const cross_has_default_platform = !cross_is_wasm;

        // Build builtins object file for this target.
        // Non-extern (RocOps-ABI) object is not linked into executables; only
        // wasm32 merges compiler-rt below for the eval/REPL pipeline.
        const cross_builtins_obj = addBuiltinsObject(b, roc_modules, b.fmt("roc_builtins_{s}", .{cross_target.name}), "src/builtins/static_lib.zig", cross_resolved_target, optimize, false, false);

        const cross_wasm32_compiler_rt_obj: ?*Step.Compile = if (cross_is_wasm) blk: {
            const compiler_rt_obj = b.addObject(.{
                .name = b.fmt("compiler_rt_{s}", .{cross_target.name}),
                .root_module = compilerRtModule(b, .{
                    .target = cross_resolved_target,
                    .optimize = optimize,
                    .strip = program_object_strip,
                    .omit_frame_pointer = program_object_omit_frame_pointer,
                }),
            });
            compiler_rt_obj.bundle_compiler_rt = false;
            configureBackend(compiler_rt_obj, cross_resolved_target);
            break :blk compiler_rt_obj;
        } else null;

        const cross_builtins_bin = if (cross_wasm32_compiler_rt_obj) |compiler_rt_obj| blk: {
            const link_cross_wasm32_builtins = b.addSystemCommand(&.{ b.graph.zig_exe, "wasm-ld", "-r" });
            link_cross_wasm32_builtins.addArg("-o");
            const merged_cross_wasm32_builtins = link_cross_wasm32_builtins.addOutputFileArg("roc_builtins.o");
            link_cross_wasm32_builtins.addFileArg(cross_builtins_obj.getEmittedBin());
            link_cross_wasm32_builtins.addFileArg(compiler_rt_obj.getEmittedBin());
            break :blk merged_cross_wasm32_builtins;
        } else cross_builtins_obj.getEmittedBin();

        // Copy builtins object for this target for embedding into CLI
        // Used by `roc build --opt=dev --target=X` to link the app object with builtins
        const builtins_ext = if (cross_target.query.os_tag == .windows) "roc_builtins.obj" else "roc_builtins.o";
        const copy_cross_builtins = embedded_assets;
        _ = copy_cross_builtins.addCopyFile(
            cross_builtins_bin,
            b.pathJoin(&.{ "targets", cross_target.name, builtins_ext }),
        );

        // Standalone wasm builds compose compiler-rt into the Roc-owned object
        // and localize it before the platform link. Keep it separate from the
        // extern builtins object so compiler support is never a public archive
        // member or a platform-resolvable global.
        if (cross_wasm32_compiler_rt_obj) |compiler_rt_obj| {
            const copy_cross_compiler_rt = embedded_assets;
            _ = copy_cross_compiler_rt.addCopyFile(
                compiler_rt_obj.getEmittedBin(),
                b.pathJoin(&.{ "targets", cross_target.name, "roc_compiler_rt.o" }),
            );
        }

        // Extern-symbol-mode builtins object for this target (the symbol ABI).
        const cross_builtins_extern_obj = addBuiltinsObject(b, roc_modules, b.fmt("roc_builtins_extern_{s}", .{cross_target.name}), "src/builtins/extern_static_lib.zig", cross_resolved_target, optimize, cross_bundle_compiler_rt, false);
        // This object links into -nostdlib executables, and a freestanding
        // default-platform program has no libc at all, so nothing in the link
        // defines the stack protector's `__stack_chk_fail` and
        // `__stack_chk_guard`. Zig turns the protector on in safe build modes
        // for the targets it assumes always link libc, the BSDs among them.
        cross_builtins_extern_obj.root_module.stack_protector = false;
        const cross_builtins_extern_bin = runtimeObjectBin(b, cross_builtins_extern_obj, bti_objects.bin(cross_builtins_extern_obj));

        const builtins_extern_ext = if (cross_target.query.os_tag == .windows) "roc_builtins_extern.obj" else "roc_builtins_extern.o";
        {
            const cross_boxy_runtime_obj = addBoxyRuntimeObject(b, roc_modules, b.fmt("roc_boxy_runtime_{s}", .{cross_target.name}), "src/boxy_runtime/static_lib.zig", cross_resolved_target, false);
            const cross_boxy_runtime_bin = runtimeObjectBin(b, cross_boxy_runtime_obj, bti_objects.bin(cross_boxy_runtime_obj));
            const boxy_runtime_ext = if (cross_target.query.os_tag == .windows) "roc_boxy_runtime.obj" else "roc_boxy_runtime.o";
            embedded_digests.addArg(b.fmt("boxy_runtime_{s}", .{cross_target.name}));
            embedded_digests.addFileArg(cross_boxy_runtime_bin);
            _ = embedded_assets.addCopyFile(
                cross_boxy_runtime_bin,
                b.pathJoin(&.{ "targets", cross_target.name, boxy_runtime_ext }),
            );
            // A fast dev link of a 64-bit x86 or ARM executable (Linux,
            // FreeBSD, NetBSD, macOS or Windows; `fastDevLinkFormat` in
            // src/cli/main.zig) places the builtins and the Boxy runtime as
            // one unit image, converted here once (src/build/support_image.zig).
            const os = cross_target.query.os_tag.?;
            const fast_dev_link_target = (cross_target.query.cpu_arch == .x86_64 or cross_target.query.cpu_arch == .aarch64) and
                (os == .linux or os == .macos or os == .windows or os == .freebsd or os == .netbsd);
            if (fast_dev_link_target) {
                const convert = b.addRunArtifact(support_image_tool);
                const image = convert.addOutputFileArg("roc_support.rbxu");
                convert.addFileArg(cross_builtins_extern_bin);
                convert.addFileArg(cross_boxy_runtime_bin);
                _ = embedded_assets.addCopyFile(image, b.pathJoin(&.{ "targets", cross_target.name, "roc_support.rbxu" }));
            }
        }
        const copy_cross_builtins_extern = embedded_assets;
        embedded_digests.addArg(b.fmt("builtins_extern_{s}", .{cross_target.name}));
        embedded_digests.addFileArg(cross_builtins_extern_bin);
        _ = copy_cross_builtins_extern.addCopyFile(
            cross_builtins_extern_bin,
            b.pathJoin(&.{ "targets", cross_target.name, builtins_extern_ext }),
        );

        // Stack-checked twins of the wasm builtins and boxy runtime objects,
        // linked instead of them when a platform reserves low memory (see
        // `src/builtins/stack_guard.zig`).
        if (cross_is_wasm) {
            const checked_builtins_obj = addBuiltinsObject(b, roc_modules, b.fmt("roc_builtins_extern_stack_checked_{s}", .{cross_target.name}), "src/builtins/extern_static_lib_stack_checked.zig", cross_resolved_target, optimize, cross_bundle_compiler_rt, true);
            embedded_digests.addArg(b.fmt("builtins_extern_stack_checked_{s}", .{cross_target.name}));
            embedded_digests.addFileArg(checked_builtins_obj.getEmittedBin());
            _ = embedded_assets.addCopyFile(
                checked_builtins_obj.getEmittedBin(),
                b.pathJoin(&.{ "targets", cross_target.name, "roc_builtins_extern_stack_checked.o" }),
            );

            const checked_boxy_runtime_obj = addBoxyRuntimeObject(b, roc_modules, b.fmt("roc_boxy_runtime_stack_checked_{s}", .{cross_target.name}), "src/boxy_runtime/static_lib_stack_checked.zig", cross_resolved_target, true);
            embedded_digests.addArg(b.fmt("boxy_runtime_stack_checked_{s}", .{cross_target.name}));
            embedded_digests.addFileArg(checked_boxy_runtime_obj.getEmittedBin());
            _ = embedded_assets.addCopyFile(
                checked_boxy_runtime_obj.getEmittedBin(),
                b.pathJoin(&.{ "targets", cross_target.name, "roc_boxy_runtime_stack_checked.o" }),
            );
        }

        if (cross_has_default_platform) {
            const default_platform_os = cross_target.query.os_tag orelse .freestanding;
            const default_platform_root_source = if (default_platform_os == .linux)
                b.path("src/default_platform/linux_runtime.zig")
            else if (default_platform_os == .freebsd or default_platform_os == .netbsd)
                b.path("src/default_platform/bsd_runtime.zig")
            else
                b.path("src/default_platform/c_runtime.zig");

            const default_platform_runtime_obj = addDefaultPlatformObject(b, roc_modules, b.fmt("roc_default_runtime_{s}", .{cross_target.name}), default_platform_root_source, cross_resolved_target, false);
            const default_platform_runtime_bin = bti_objects.bin(default_platform_runtime_obj);

            const copy_default_platform_runtime = embedded_assets;
            const default_runtime_ext = if (cross_target.query.os_tag == .windows) "roc_default_runtime.obj" else "roc_default_runtime.o";
            _ = copy_default_platform_runtime.addCopyFile(
                default_platform_runtime_bin,
                b.pathJoin(&.{ "targets", cross_target.name, default_runtime_ext }),
            );
            embedded_digests.addArg(b.fmt("default_runtime_{s}", .{cross_target.name}));
            embedded_digests.addFileArg(default_platform_runtime_bin);

            // The synthetic default platform is freestanding on Linux, FreeBSD
            // and NetBSD: it links no libc and has no external platform host,
            // so nothing else in its links is certain to provide compiler-rt
            // or the C math and memory routines code generation calls. On
            // OpenBSD it links only the libc stub below, and the math
            // routines live in libm. Keep that carrier explicit and
            // default-platform-owned instead of hiding it in the machine-code
            // shim, which is also linked with user hosts. A shared-memory run
            // and every standalone default-platform link consume it. Each
            // routine gets its own section so a link keeps only the ones it
            // references, and the object carries no debug info: a linker
            // keeps an input's debug sections even when it discards all of
            // that input's code, so they would be copied into every
            // executable whether or not it calls anything here.
            if (default_platform_os == .linux or default_platform_os == .freebsd or default_platform_os == .netbsd or default_platform_os == .openbsd) {
                const default_platform_compiler_rt_obj = b.addObject(.{
                    .name = b.fmt("roc_default_compiler_rt_{s}", .{cross_target.name}),
                    .root_module = compilerRtModule(b, .{
                        .target = cross_resolved_target,
                        .optimize = .fast,
                        .strip = true,
                        .omit_frame_pointer = false,
                        .unwind_tables = programObjectUnwindTables(cross_resolved_target),
                    }),
                });
                default_platform_compiler_rt_obj.bundle_compiler_rt = false;
                default_platform_compiler_rt_obj.link_function_sections = true;
                default_platform_compiler_rt_obj.link_data_sections = true;
                configureProgramObject(default_platform_compiler_rt_obj, cross_resolved_target);
                const default_platform_compiler_rt_bin = bti_objects.bin(default_platform_compiler_rt_obj);

                const copy_default_platform_compiler_rt = embedded_assets;
                _ = copy_default_platform_compiler_rt.addCopyFile(
                    default_platform_compiler_rt_bin,
                    b.pathJoin(&.{ "targets", cross_target.name, "roc_default_compiler_rt.o" }),
                );
                embedded_digests.addArg(b.fmt("default_compiler_rt_{s}", .{cross_target.name}));
                embedded_digests.addFileArg(default_platform_compiler_rt_bin);
            }

            // OpenBSD only lets libc make system calls, so its default
            // platform runs on the system libc: roc links its own startup
            // object and a stub libc.so, and the executable binds to the
            // installed libc when it loads. Nothing comes from the machine
            // `roc` runs on.
            if (default_platform_os == .openbsd) {
                const crt0 = openBsdStartup(b, cross_resolved_target, cross_target.name);
                const libc_stub = openBsdLibcStub(b, cross_resolved_target);
                for ([_]struct { name: []const u8, file: []const u8, path: std.Build.LazyPath }{
                    .{ .name = "default_crt0", .file = "crt0.o", .path = crt0 },
                    .{ .name = "default_libc", .file = "libc.so", .path = libc_stub },
                }) |input| {
                    _ = embedded_assets.addCopyFile(input.path, b.pathJoin(&.{ "targets", cross_target.name, input.file }));
                    embedded_digests.addArg(b.fmt("{s}_{s}", .{ input.name, cross_target.name }));
                    embedded_digests.addFileArg(input.path);
                }
            }

            const default_platform_executable_obj = addDefaultPlatformObject(b, roc_modules, b.fmt("roc_default_platform_{s}", .{cross_target.name}), default_platform_root_source, cross_resolved_target, true);
            const default_platform_executable_bin = bti_objects.bin(default_platform_executable_obj);

            const copy_default_platform_executable = embedded_assets;
            embedded_digests.addArg(b.fmt("default_platform_{s}", .{cross_target.name}));
            embedded_digests.addFileArg(default_platform_executable_bin);
            const default_platform_ext = if (cross_target.query.os_tag == .windows) "roc_default_platform.obj" else "roc_default_platform.o";
            _ = copy_default_platform_executable.addCopyFile(
                default_platform_executable_bin,
                b.pathJoin(&.{ "targets", cross_target.name, default_platform_ext }),
            );
        }
    }

    // The libSystem stub every Mach-O link without a platform sysroot links
    // against. Embedded rather than found on disk, so `roc` carries no path
    // from the machine that built it and cross-links macOS from any host.
    if (!host_only or target.result.os.tag == .macos) {
        const libsystem_tbd = b.path("src/cli/darwin/usr/lib/libSystem.tbd");
        _ = embedded_assets.addCopyFile(libsystem_tbd, "darwin/libSystem.tbd");
        embedded_digests.addArg("darwin_libsystem_tbd");
        embedded_digests.addFileArg(libsystem_tbd);
    }

    const copy_default_mingw_runtime = embedded_assets;
    for ([_]struct { name: []const u8, arch: std.Target.Cpu.Arch }{
        .{ .name = "x64mingw", .arch = .x86_64 },
        .{ .name = "arm64mingw", .arch = .aarch64 },
    }) |entry| {
        if (host_only and (target.result.os.tag != .windows or target.result.cpu.arch != entry.arch)) continue;
        for (mingw_runtime_files) |filename| {
            _ = copy_default_mingw_runtime.addCopyFile(
                b.path(b.pathJoin(&.{ "test/fx/platform/targets", entry.name, filename })),
                b.pathJoin(&.{ "targets", entry.name, filename }),
            );
        }
    }

    for ([_]struct { name: []const u8, arch: std.Target.Cpu.Arch }{
        .{ .name = "x64win", .arch = .x86_64 },
        .{ .name = "arm64win", .arch = .aarch64 },
    }) |entry| {
        if (host_only and (target.result.os.tag != .windows or target.result.cpu.arch != entry.arch)) continue;
        _ = embedded_assets.addCopyFile(
            msvcRuntimeLib(b, entry.name),
            b.pathJoin(&.{ "targets", entry.name, msvc_runtime.runtime_archive }),
        );
        const import_source = msvc_runtime.importLibrarySourceTarget(entry.name);
        for (msvc_runtime.import_libraries) |filename| {
            _ = embedded_assets.addCopyFile(
                b.path(b.pathJoin(&.{ "test/fx/platform/targets", import_source, filename })),
                b.pathJoin(&.{ "targets", entry.name, filename }),
            );
        }
    }

    const embedded_assets_source = embedded_assets.add("embedded_assets.zig",
        \\pub fn file(comptime path: []const u8) []const u8 {
        \\    return @embedFile(path);
        \\}
    );
    exe.root_module.addAnonymousImport("embedded_assets", .{ .root_source_file = embedded_assets_source });

    const use_bundled_deps = dependency_source.isBundled();

    const use_binaryen = use_bundled_deps and !host_only;

    const config = b.addOptions();
    config.addOption(bool, "llvm", true);
    config.addOption(bool, "binaryen", use_binaryen);
    config.addOption(bool, "host_only", host_only);
    exe.root_module.addOptions("config", config);
    exe.root_module.addAnonymousImport("legal_details", .{ .root_source_file = b.path("legal_details") });
    exe.root_module.addAnonymousImport("embedded_digests", .{ .root_source_file = embedded_digests_source });

    if (use_dynamic_llvm_deps) {
        const llvm_deps_so = addDynamicLlvmDepsLib(b, target, dependency_source);
        exe.root_module.linkLibrary(llvm_deps_so);
        // Works both from `<prefix>/bin/roc` (`$ORIGIN/../lib`) and directly from
        // `.zig-cache/o/<hash>/roc` (`$ORIGIN/../../../zig-out/lib`), regardless of CWD.
        exe.root_module.addRPathSpecial("$ORIGIN/../lib");
        exe.root_module.addRPathSpecial("$ORIGIN/../../../zig-out/lib");
        const install_so = b.addInstallArtifact(llvm_deps_so, .{});
        exe.step.dependOn(&install_so.step);
    } else {
        const llvm_paths_exe = llvmPaths(b, target, dependency_source);
        exe.root_module.addLibraryPath(llvm_paths_exe.lib);
        exe.root_module.addIncludePath(llvm_paths_exe.include);
        if (use_binaryen) {
            addStaticBinaryenOptionsToModule(exe.root_module);
        }
        addStaticLlvmOptionsToModule(b, exe.root_module, llvm_paths_exe.include);
    }

    add_tracy(b, roc_modules.build_options, exe, target, true, tracy);

    exe.root_module.linkLibrary(zstd.artifact("zstd"));

    return .{
        .exe = exe,
        .machine_code_shim_test = machine_code_shim_test_for_registry,
        .machine_code_shim_archive_check = machine_code_shim_archive_check_for_registry,
        .boundary_link_tests = boundary_link_tests,
        .machine_code_shim_archive_test = machine_code_shim_archive_test_for_registry,
        .archive_member_names_test = archive_member_names_test_for_registry,
    };
}

/// Produce a cached executable path. When `macho_strip_tool` is given and
/// the target is macOS, the runtime copy is produced by that tool (which
/// removes the dyld export trie and weak-bind info; see
/// src/cli/macho/DyldExportStrip.zig) instead of installing the linked
/// artifact directly. Fixture runners use this path independent of installs.
fn executableRuntimePath(b: *std.Build, exe: *Step.Compile, macho_strip_tool: ?*Step.Compile) std.Build.LazyPath {
    if (macho_strip_tool) |tool| {
        if (exe.root_module.resolved_target.?.result.os.tag == .macos) {
            const strip_run = b.addRunArtifact(tool);
            strip_run.addFileArg(exe.getEmittedBin());
            return strip_run.addOutputFileArg(exe.out_filename);
        }
    }
    return exe.getEmittedBin();
}

var link_artifact_tool: ?*Step.Compile = null;

fn linkArtifactTool(b: *std.Build) *Step.Compile {
    if (link_artifact_tool) |tool| return tool;
    const tool = b.addExecutable(.{
        .name = "link_artifact",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/link_artifact.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
        }),
    });
    configureBackend(tool, b.graph.host);
    link_artifact_tool = tool;
    return tool;
}

/// Installs a local debug executable without copying its ~1.2-1.8 GB ELF bytes on
/// POSIX hosts: symlinks `<prefix>/bin/<name>` directly to the cached artifact.
/// Falls back to a normal install copy on Windows or cross-OS builds.
fn addLinkOrInstallDebugExe(b: *std.Build, exe: *Step.Compile, macho_strip_tool: ?*Step.Compile) *Step {
    const target_os = exe.root_module.resolved_target.?.result.os.tag;
    if (builtin.target.os.tag == .windows or target_os != builtin.target.os.tag) {
        return addInstallMaybeStrippedExe(b, exe, macho_strip_tool);
    }
    const run = b.addRunArtifact(linkArtifactTool(b));
    run.setName(b.fmt("link {s}", .{exe.out_filename}));
    run.has_side_effects = true;
    run.addFileArg2(executableRuntimePath(b, exe, macho_strip_tool), .{ .make_absolute = true });
    run.addDirectoryArg2(.{ .relative = .{ .base = .install_bin } }, .{ .make_absolute = true });
    run.addArg(exe.out_filename);
    return &run.step;
}

fn addInstallMaybeStrippedExe(b: *std.Build, exe: *Step.Compile, macho_strip_tool: ?*Step.Compile) *Step {
    if (exe.root_module.resolved_target.?.result.os.tag == .macos and macho_strip_tool != null) {
        return &b.addInstallBinFile(executableRuntimePath(b, exe, macho_strip_tool), exe.out_filename).step;
    }
    return &b.addInstallArtifact(exe, .{}).step;
}

/// Fails the build when `binary` contains the checkout or a Zig cache
/// directory, which would make it differ from the same commit built anywhere
/// else (see src/build/build_path_check.zig).
fn addBuildPathCheck(b: *std.Build, binary: std.Build.LazyPath) *Step {
    const tool = b.addExecutable(.{
        .name = "build_path_check",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/build_path_check.zig"),
            .target = hostToolTarget(b, .debug),
            .optimize = .debug,
        }),
    });
    configureBackend(tool, b.graph.host);
    const run = b.addRunArtifact(tool);
    // An output makes the result cacheable, so an unchanged binary is not
    // rescanned on every build.
    _ = run.addOutputFileArg("build_path_check.stamp");
    run.addFileArg(binary);
    run.addDirectoryArg(b.path("."));
    run.addArg(b.graph.zig_exe);
    return &run.step;
}

fn install_and_run(
    b: *std.Build,
    no_bin: bool,
    exe: *Step.Compile,
    macho_strip_tool: ?*Step.Compile,
    build_step: *Step,
    run_step: *Step,
    run_args: []const []const u8,
) ?*Step {
    return install_and_run_ex(b, no_bin, exe, macho_strip_tool, build_step, run_step, run_args, false);
}

fn install_and_run_ex(
    b: *std.Build,
    no_bin: bool,
    exe: *Step.Compile,
    macho_strip_tool: ?*Step.Compile,
    build_step: *Step,
    run_step: *Step,
    run_args: []const []const u8,
    link_only_install: bool,
) ?*Step {
    if (no_bin) {
        // No build, just build, don't actually install or run.
        if (run_step != build_step) {
            run_step.dependOn(build_step);
        }
        build_step.dependOn(&exe.step);
        b.getInstallStep().dependOn(&exe.step);
        return null;
    } else {
        const install_step = if (link_only_install)
            addLinkOrInstallDebugExe(b, exe, macho_strip_tool)
        else
            addInstallMaybeStrippedExe(b, exe, macho_strip_tool);

        // Add a step to print success message after build completes
        const success_step = PrintBuildSuccessStep.create(b);
        success_step.step.dependOn(install_step);
        build_step.dependOn(&success_step.step);

        b.getInstallStep().dependOn(install_step);

        // `addRunArtifact` runs the cached executable directly; avoid forcing a
        // gigabyte install copy on `zig build run`.
        const run = b.addRunArtifact(exe);
        if (run_args.len != 0) run.addArgs(run_args);
        run.addPassthruArgs();
        run_step.dependOn(&run.step);
        return install_step;
    }
}

fn createTestHarnessModule(b: *std.Build, roc_modules: modules.RocModules) *std.Build.Module {
    return b.createModule(.{
        .root_source_file = b.path("src/build/test_harness.zig"),
        .imports = &.{
            .{ .name = "collections", .module = roc_modules.collections },
            .{ .name = "build_options", .module = roc_modules.build_options },
        },
    });
}

/// The most recently configured compile step that links the embedded LLVM
/// libraries, when the build host is Windows. Each such step waits for the
/// previous one there: several of their links at once exhaust a hosted
/// Windows runner's memory.
var windows_llvm_link_chain: ?*Step = null;

/// Links the embedded LLVM libraries into compile steps and gives them the
/// `llvm_compile` module.
const LlvmSupport = struct {
    b: *std.Build,
    target: ResolvedTarget,
    dependency_source: DependencySource,
    llvm_codegen_module: *std.Build.Module,
    llvm_compile_module: *std.Build.Module,
    zstd: *Dependency,

    fn addLink(self: LlvmSupport, step: *Step.Compile) void {
        const llvm_paths = llvmPaths(self.b, self.target, self.dependency_source);
        if (self.b.graph.host.result.os.tag == .windows) {
            if (windows_llvm_link_chain) |previous| step.step.dependOn(previous);
            windows_llvm_link_chain = &step.step;
        }
        step.root_module.addLibraryPath(llvm_paths.lib);
        step.root_module.addIncludePath(llvm_paths.include);
        addStaticLlvmOptionsToModule(self.b, step.root_module, llvm_paths.include);
        step.root_module.linkLibrary(self.zstd.artifact("zstd"));
    }

    fn add(self: LlvmSupport, step: *Step.Compile) void {
        self.addLink(step);
        step.root_module.addImport("llvm_codegen", self.llvm_codegen_module);
        step.root_module.addImport("llvm_compile", self.llvm_compile_module);
    }
};

/// Builds Zig test binaries that compile against every Roc module and the
/// baked builtins, optionally linking the embedded LLVM libraries.
const RocTestBinaries = struct {
    b: *std.Build,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    test_filters: []const []const u8,
    roc_modules: modules.RocModules,
    compiled_builtins_module: *std.Build.Module,
    write_compiled_builtins: *Step.WriteFile,
    flag_enable_tracy: ?[]const u8,
    llvm_support: LlvmSupport,

    /// One Zig test binary: its name, its root source file, and whether it
    /// links the embedded LLVM libraries.
    const Spec = struct {
        name: []const u8,
        root: []const u8,
        links_llvm: bool,
    };

    fn add(self: RocTestBinaries, spec: Spec) *Step.Compile {
        const b = self.b;
        const test_step = b.addTest(.{
            .name = spec.name,
            .root_module = b.createModule(.{
                .root_source_file = b.path(spec.root),
                .target = self.target,
                .optimize = self.optimize,
                .link_libc = true,
            }),
            .filters = self.test_filters,
        });
        self.roc_modules.addAll(test_step);
        test_step.root_module.addImport("compiled_builtins", self.compiled_builtins_module);
        test_step.step.dependOn(&self.write_compiled_builtins.step);
        if (spec.links_llvm) self.llvm_support.add(test_step);
        add_tracy(b, self.roc_modules.build_options, test_step, self.target, true, self.flag_enable_tracy);
        return test_step;
    }
};

const ParsedBuildArgs = struct {
    run_args: []const []const u8,
    test_filters: []const []const u8,
};

fn parseBuildArgs(b: *std.Build) ParsedBuildArgs {
    return .{
        .run_args = b.option([]const []const u8, "run-arg", "Arguments passed to a run step (repeatable)") orelse &.{},
        .test_filters = b.option([]const []const u8, "test-filter", "Select tests containing a substring (repeatable)") orelse &.{},
    };
}

fn add_tracy(
    b: *std.Build,
    module_build_options: *std.Build.Module,
    base: *Step.Compile,
    target: ResolvedTarget,
    links_llvm: bool,
    tracy: ?[]const u8,
) void {
    base.root_module.addImport("build_options", module_build_options);
    if (tracy) |tracy_path| {
        const client_cpp = b.pathJoin(
            &[_][]const u8{ tracy_path, "public", "TracyClient.cpp" },
        );

        // On mingw, we need to opt into windows 7+ to get some features required by tracy.
        const tracy_c_flags: []const []const u8 = if (target.result.os.tag == .windows and target.result.abi == .gnu)
            &[_][]const u8{ "-DTRACY_ENABLE=1", "-fno-sanitize=undefined", "-D_WIN32_WINNT=0x601" }
        else
            &[_][]const u8{ "-DTRACY_ENABLE=1", "-fno-sanitize=undefined" };

        base.root_module.addIncludePath(.{ .cwd_relative = tracy_path });
        base.root_module.addCSourceFile(.{ .file = .{ .cwd_relative = client_cpp }, .flags = tracy_c_flags });
        base.root_module.addCSourceFile(.{ .file = .{ .cwd_relative = "src/build/tracy-shutdown.cpp" }, .flags = tracy_c_flags });
        if (!links_llvm) {
            base.root_module.linkSystemLibrary("c++", .{ .use_pkg_config = .no });
        }
        base.root_module.link_libc = true;

        if (target.result.os.tag == .windows) {
            base.root_module.linkSystemLibrary("dbghelp", .{});
            base.root_module.linkSystemLibrary("ws2_32", .{});
        }
    }
}

const DependencySource = union(enum) {
    downloaded_bundle,
    local_bundle: []const u8,
    custom_llvm: []const u8,
    system_llvm,

    fn isBundled(self: DependencySource) bool {
        return switch (self) {
            .downloaded_bundle, .local_bundle => true,
            .custom_llvm, .system_llvm => false,
        };
    }
};

const LlvmPaths = struct {
    include: std.Build.LazyPath,
    lib: std.Build.LazyPath,
};

fn llvmPaths(b: *std.Build, target: ResolvedTarget, source: DependencySource) LlvmPaths {
    switch (source) {
        .local_bundle, .custom_llvm => |path| {
            const root = b.graph.cwdRelativePath(path);
            return .{ .include = root.path(b, "include"), .lib = root.path(b, "lib") };
        },
        .system_llvm => {
            const llvm_config = b.findProgram(.{ .names = &.{"llvm-config"} }) orelse
                @panic("-Dsystem-llvm requires llvm-config on PATH");
            return .{
                .include = b.graph.cwdRelativePath(runLlvmConfig(b, llvm_config, "--includedir")),
                .lib = b.graph.cwdRelativePath(runLlvmConfig(b, llvm_config, "--libdir")),
            };
        },
        .downloaded_bundle => {
            const raw_triple = target.result.linuxTriple(b.allocator) catch @panic("OOM");
            const triple = supported_deps_triples.get(raw_triple) orelse {
                std.log.err("Target {s} is not supported by roc-bootstrap; provide -Droc-deps-path, -Dllvm-path or -Dsystem-llvm", .{raw_triple});
                std.process.exit(1);
            };
            const name = b.fmt("roc_deps_{s}", .{triple});
            // The bundle is required, so use the exiting form: when it still has to be
            // fetched, the build marks it needed and exits for the fetch and rerun. A null
            // return would let the script end early and Zig 0.17 would then reject any
            // `-D` option declared after this point as invalid.
            const deps = b.dependency(name, .{});
            return .{ .include = deps.path("include"), .lib = deps.path("lib") };
        },
    }
}

const supported_deps_triples = std.StaticStringMap([]const u8).initComptime(.{
    .{ "aarch64-macos-none", "aarch64_macos_none" },
    .{ "aarch64-linux-musl", "aarch64_linux_musl" },
    .{ "aarch64-windows-gnu", "aarch64_windows_gnu" },
    .{ "arm-linux-musleabihf", "arm_linux_musleabihf" },
    .{ "x86-linux-musl", "x86_linux_musl" },
    .{ "x86_64-linux-musl", "x86_64_linux_musl" },
    .{ "x86_64-macos-none", "x86_64_macos_none" },
    .{ "x86_64-windows-gnu", "x86_64_windows_gnu" },
    // We also support the gnu linux targets.
    // For those, we just map to musl.
    .{ "aarch64-linux-gnu", "aarch64_linux_musl" },
    .{ "arm-linux-gnueabihf", "arm_linux_musleabihf" },
    .{ "x86-linux-gnu", "x86_linux_musl" },
    .{ "x86_64-linux-gnu", "x86_64_linux_musl" },
});

// The following is adapted from the Zig compiler at https://codeberg.org/ziglang/zig and licensed under the MIT license. Thanks, Zig team!
/// The `zig_llvm.cpp` bindings, compiled once per target and optimize mode and
/// linked into every binary that links LLVM for that pair.
const ZigLlvmLibrary = struct {
    query: std.Target.Query,
    optimize: OptimizeMode,
    library: *Step.Compile,
};
var zig_llvm_libraries: std.ArrayList(ZigLlvmLibrary) = .empty;

fn zigLlvmLibrary(b: *std.Build, mod: *std.Build.Module, llvm_include: std.Build.LazyPath) *Step.Compile {
    const target = mod.resolved_target.?;
    const optimize = mod.optimize.?;
    for (zig_llvm_libraries.items) |entry| {
        if (entry.optimize == optimize and entry.query.eql(target.query)) return entry.library;
    }
    const cpp_cflags = exe_cflags ++ [_][]const u8{"-DNDEBUG=1"};
    const library = b.addLibrary(.{
        .name = "zig_llvm",
        .linkage = .static,
        .root_module = b.createModule(.{
            .target = target,
            .optimize = optimize,
            .link_libcpp = if (target.result.os.tag != .windows or target.result.abi != .msvc) true else null,
        }),
    });
    library.root_module.addIncludePath(llvm_include);
    library.root_module.addCSourceFiles(.{
        .files = &cpp_sources,
        .flags = &cpp_cflags,
    });
    zig_llvm_libraries.append(b.allocator, .{ .query = target.query, .optimize = optimize, .library = library }) catch @panic("OOM");
    return library;
}

/// Native Linux glibc hosts can link bundled LLVM/LLD once into a cached
/// `libroc_llvm_deps.so` shared library for local host-only Debug builds.
fn hostOnlyDebugExeTarget(
    b: *std.Build,
    target: ResolvedTarget,
    optimize: OptimizeMode,
    host_only: bool,
    dependency_source: DependencySource,
) ResolvedTarget {
    if (host_only and
        optimize == .debug and
        dependency_source.isBundled() and
        builtin.target.os.tag == .linux and
        b.graph.host.result.abi == .gnu and
        !b.user_input_options.contains("target") and
        target.result.os.tag == .linux and
        target.result.cpu.arch == b.graph.host.result.cpu.arch)
    {
        return b.graph.host;
    }
    return target;
}

fn canUseDynamicLlvmDeps(
    target: ResolvedTarget,
    optimize: OptimizeMode,
    host_only: bool,
    dependency_source: DependencySource,
) bool {
    return host_only and
        optimize == .debug and
        dependency_source.isBundled() and
        target.result.os.tag == .linux and
        target.result.abi == .gnu;
}

const DynamicLlvmDepsEntry = struct {
    query: std.Target.Query,
    library: *Step.Compile,
};
var dynamic_llvm_deps_libs: std.ArrayList(DynamicLlvmDepsEntry) = .empty;

fn addDynamicLlvmDepsLib(b: *std.Build, target: ResolvedTarget, dependency_source: DependencySource) *Step.Compile {
    for (dynamic_llvm_deps_libs.items) |entry| {
        if (entry.query.eql(target.query)) return entry.library;
    }
    const llvm_paths_lib = llvmPaths(b, target, dependency_source);
    const lib = b.addLibrary(.{
        .name = "roc_llvm_deps",
        .linkage = .dynamic,
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/roc_llvm_deps_anchor.zig"),
            .target = target,
            .optimize = .fast,
            .strip = true,
            .pic = true,
            .link_libc = true,
            .link_libcpp = true,
        }),
    });
    lib.use_llvm = true;
    lib.use_lld = true;
    lib.root_module.addLibraryPath(llvm_paths_lib.lib);
    lib.root_module.addIncludePath(llvm_paths_lib.include);
    const cpp_cflags = exe_cflags ++ [_][]const u8{ "-DNDEBUG=1", "-fPIC" };
    lib.root_module.addCSourceFiles(.{
        .files = &cpp_sources,
        .flags = &cpp_cflags,
    });
    const link_static = std.Build.Module.LinkSystemLibraryOptions{
        .preferred_link_mode = .static,
        .search_strategy = .mode_first,
    };
    for (lld_libs) |lib_name| lib.root_module.linkSystemLibrary(lib_name, link_static);
    for (llvm_libs) |lib_name| lib.root_module.linkSystemLibrary(lib_name, link_static);
    // Bundled libz.a is built without -fPIC; link host dynamic libz.so instead.
    lib.root_module.linkSystemLibrary("z", .{ .preferred_link_mode = .dynamic, .search_strategy = .mode_first });
    dynamic_llvm_deps_libs.append(b.allocator, .{ .query = target.query, .library = lib }) catch @panic("OOM");
    return lib;
}

fn addStaticLlvmOptionsToModule(b: *std.Build, mod: *std.Build.Module, llvm_include: std.Build.LazyPath) void {
    mod.linkLibrary(zigLlvmLibrary(b, mod, llvm_include));

    const link_static = std.Build.Module.LinkSystemLibraryOptions{
        .preferred_link_mode = .static,
        .search_strategy = .mode_first,
    };
    for (lld_libs) |lib_name| {
        mod.linkSystemLibrary(lib_name, link_static);
    }

    for (llvm_libs) |lib_name| {
        mod.linkSystemLibrary(lib_name, link_static);
    }

    mod.linkSystemLibrary("z", link_static);

    if (mod.resolved_target.?.result.os.tag != .windows or mod.resolved_target.?.result.abi != .msvc) {
        // Use Zig's bundled static libc++ to keep the binary statically linked
        mod.link_libcpp = true;
    }

    if (mod.resolved_target.?.result.os.tag == .windows) {
        mod.linkSystemLibrary("ws2_32", .{});
        mod.linkSystemLibrary("version", .{});
        mod.linkSystemLibrary("uuid", .{});
        mod.linkSystemLibrary("ole32", .{});
    }
}

fn addStaticBinaryenOptionsToModule(mod: *std.Build.Module) void {
    const link_static = std.Build.Module.LinkSystemLibraryOptions{
        .preferred_link_mode = .static,
        .search_strategy = .mode_first,
    };
    mod.addCSourceFile(.{
        .file = .{ .cwd_relative = "src/build/zig_binaryen.cpp" },
        .flags = &exe_cflags,
    });
    mod.linkSystemLibrary("binaryen", link_static);
}

const cpp_sources = [_][]const u8{
    "src/build/zig_llvm.cpp",
};

const exe_cflags = [_][]const u8{
    "-std=c++17",
    "-D__STDC_CONSTANT_MACROS",
    "-D__STDC_FORMAT_MACROS",
    "-D__STDC_LIMIT_MACROS",
    "-D_GNU_SOURCE",
    "-fno-exceptions",
    "-fno-rtti",
    "-fno-stack-protector",
    "-fvisibility-inlines-hidden",
    "-Wno-type-limits",
    "-Wno-missing-braces",
    "-Wno-comment",
};
const lld_libs = [_][]const u8{
    "lldMinGW",
    "lldELF",
    "lldCOFF",
    "lldWasm",
    "lldMachO",
    "lldCommon",
};
// This list can be re-generated with `llvm-config --libfiles` and then
// reformatting using your favorite text editor. Note we do not execute
// `llvm-config` here because we are cross compiling. Also omit LLVMTableGen
// from these libs.
const llvm_libs = [_][]const u8{
    "LLVMWindowsManifest",
    "LLVMXRay",
    "LLVMLibDriver",
    "LLVMDlltoolDriver",
    "LLVMTextAPIBinaryReader",
    "LLVMCoverage",
    "LLVMLineEditor",
    "LLVMXCoreDisassembler",
    "LLVMXCoreCodeGen",
    "LLVMXCoreDesc",
    "LLVMXCoreInfo",
    "LLVMX86TargetMCA",
    "LLVMX86Disassembler",
    "LLVMX86AsmParser",
    "LLVMX86CodeGen",
    "LLVMX86Desc",
    "LLVMX86Info",
    "LLVMWebAssemblyDisassembler",
    "LLVMWebAssemblyAsmParser",
    "LLVMWebAssemblyCodeGen",
    "LLVMWebAssemblyUtils",
    "LLVMWebAssemblyDesc",
    "LLVMWebAssemblyInfo",
    "LLVMVEDisassembler",
    "LLVMVEAsmParser",
    "LLVMVECodeGen",
    "LLVMVEDesc",
    "LLVMVEInfo",
    "LLVMSystemZDisassembler",
    "LLVMSystemZAsmParser",
    "LLVMSystemZCodeGen",
    "LLVMSystemZDesc",
    "LLVMSystemZInfo",
    "LLVMSparcDisassembler",
    "LLVMSparcAsmParser",
    "LLVMSparcCodeGen",
    "LLVMSparcDesc",
    "LLVMSparcInfo",
    "LLVMRISCVTargetMCA",
    "LLVMRISCVDisassembler",
    "LLVMRISCVAsmParser",
    "LLVMRISCVCodeGen",
    "LLVMRISCVDesc",
    "LLVMRISCVInfo",
    "LLVMPowerPCDisassembler",
    "LLVMPowerPCAsmParser",
    "LLVMPowerPCCodeGen",
    "LLVMPowerPCDesc",
    "LLVMPowerPCInfo",
    "LLVMNVPTXCodeGen",
    "LLVMNVPTXDesc",
    "LLVMNVPTXInfo",
    "LLVMSPIRVAnalysis",
    "LLVMSPIRVCodeGen",
    "LLVMSPIRVDesc",
    "LLVMSPIRVInfo",
    "LLVMMSP430Disassembler",
    "LLVMMSP430AsmParser",
    "LLVMMSP430CodeGen",
    "LLVMMSP430Desc",
    "LLVMMSP430Info",
    "LLVMMipsDisassembler",
    "LLVMMipsAsmParser",
    "LLVMMipsCodeGen",
    "LLVMMipsDesc",
    "LLVMMipsInfo",
    "LLVMLoongArchDisassembler",
    "LLVMLoongArchAsmParser",
    "LLVMLoongArchCodeGen",
    "LLVMLoongArchDesc",
    "LLVMLoongArchInfo",
    "LLVMLanaiDisassembler",
    "LLVMLanaiCodeGen",
    "LLVMLanaiAsmParser",
    "LLVMLanaiDesc",
    "LLVMLanaiInfo",
    "LLVMHexagonDisassembler",
    "LLVMHexagonCodeGen",
    "LLVMHexagonAsmParser",
    "LLVMHexagonDesc",
    "LLVMHexagonInfo",
    "LLVMBPFDisassembler",
    "LLVMBPFAsmParser",
    "LLVMBPFCodeGen",
    "LLVMBPFDesc",
    "LLVMBPFInfo",
    "LLVMAVRDisassembler",
    "LLVMAVRAsmParser",
    "LLVMAVRCodeGen",
    "LLVMAVRDesc",
    "LLVMAVRInfo",
    "LLVMARMDisassembler",
    "LLVMARMAsmParser",
    "LLVMARMCodeGen",
    "LLVMARMDesc",
    "LLVMARMUtils",
    "LLVMARMInfo",
    "LLVMAMDGPUTargetMCA",
    "LLVMAMDGPUDisassembler",
    "LLVMAMDGPUAsmParser",
    "LLVMAMDGPUCodeGen",
    "LLVMAMDGPUDesc",
    "LLVMAMDGPUUtils",
    "LLVMAMDGPUInfo",
    "LLVMAArch64Disassembler",
    "LLVMAArch64AsmParser",
    "LLVMAArch64CodeGen",
    "LLVMAArch64Desc",
    "LLVMAArch64Utils",
    "LLVMAArch64Info",
    "LLVMOrcDebugging",
    "LLVMOrcJIT",
    "LLVMWindowsDriver",
    "LLVMMCJIT",
    "LLVMJITLink",
    "LLVMInterpreter",
    "LLVMExecutionEngine",
    "LLVMRuntimeDyld",
    "LLVMOrcTargetProcess",
    "LLVMOrcShared",
    "LLVMDWP",
    "LLVMDebugInfoLogicalView",
    "LLVMDebugInfoGSYM",
    "LLVMOption",
    "LLVMObjectYAML",
    "LLVMObjCopy",
    "LLVMMCA",
    "LLVMMCDisassembler",
    "LLVMDTLTO",
    "LLVMLTO",
    "LLVMPlugins",
    "LLVMPasses",
    "LLVMCGData",
    "LLVMHipStdPar",
    "LLVMCFGuard",
    "LLVMCoroutines",
    "LLVMSandboxIR",
    "LLVMipo",
    "LLVMVectorize",
    "LLVMLinker",
    "LLVMInstrumentation",
    "LLVMFrontendOpenMP",
    "LLVMFrontendDirective",
    "LLVMFrontendAtomic",
    "LLVMFrontendOffloading",
    "LLVMFrontendOpenACC",
    "LLVMFrontendHLSL",
    "LLVMFrontendDriver",
    "LLVMExtensions",
    "LLVMDWARFLinkerParallel",
    "LLVMDWARFLinkerClassic",
    "LLVMDWARFLinker",
    "LLVMGlobalISel",
    "LLVMMIRParser",
    "LLVMAsmPrinter",
    "LLVMSelectionDAG",
    "LLVMCodeGen",
    "LLVMTarget",
    "LLVMObjCARCOpts",
    "LLVMCodeGenTypes",
    "LLVMIRPrinter",
    "LLVMInterfaceStub",
    "LLVMFileCheck",
    "LLVMFuzzMutate",
    "LLVMScalarOpts",
    "LLVMInstCombine",
    "LLVMAggressiveInstCombine",
    "LLVMTransformUtils",
    "LLVMBitWriter",
    "LLVMAnalysis",
    "LLVMProfileData",
    "LLVMSymbolize",
    "LLVMDebugInfoBTF",
    "LLVMDebugInfoPDB",
    "LLVMDebugInfoMSF",
    "LLVMDebugInfoDWARF",
    "LLVMDebugInfoDWARFLowLevel",
    "LLVMObject",
    "LLVMTextAPI",
    "LLVMMCParser",
    "LLVMIRReader",
    "LLVMAsmParser",
    "LLVMMC",
    "LLVMDebugInfoCodeView",
    "LLVMBitReader",
    "LLVMFuzzerCLI",
    "LLVMCore",
    "LLVMRemarks",
    "LLVMBitstreamReader",
    "LLVMBinaryFormat",
    "LLVMTargetParser",
    "LLVMSupport",
    "LLVMDemangle",
};

/// The display version follows Git HEAD independently of cache compatibility.
/// Declare the metadata we read so Zig's cached configure phase notices commits,
/// detached HEADs, worktrees, and packed refs without running Git on every build.
fn getCompilerVersionGit(b: *std.Build) []const u8 {
    const io = b.graph.io;
    const cwd = std.Io.Dir.cwd();
    const dot_git = b.root.joinString(b.allocator, ".git") catch @panic("OOM");
    const git_stat = cwd.statFile(io, dot_git, .{}) catch |err| switch (err) {
        error.FileNotFound => {
            dependOnExistingParentDirectory(b, dot_git);
            return "no-git";
        },
        else => std.debug.panic("cannot inspect Git metadata {s}: {t}", .{ dot_git, err }),
    };
    const git_dir = if (git_stat.kind == .directory) dir: {
        b.dependOnDirectoryMetadata(b.graph.cwdRelativePath(dot_git));
        break :dir dot_git;
    } else if (git_stat.kind == .file) dir: {
        const pointer = readVersionFile(b, dot_git) orelse return "no-git";
        const prefix = "gitdir: ";
        if (!std.mem.startsWith(u8, pointer, prefix)) return "no-git";
        break :dir std.fs.path.resolve(b.allocator, &.{ std.fs.path.dirname(dot_git).?, pointer[prefix.len..] }) catch @panic("OOM");
    } else std.debug.panic("expected Git metadata directory or pointer file: {s}", .{dot_git});
    const head = readVersionFile(b, b.pathJoin(&.{ git_dir, "HEAD" })) orelse return "no-git";
    if (!std.mem.startsWith(u8, head, "ref: ")) return shortCommit(head);
    const ref_name = head["ref: ".len..];
    const common_dir = if (readVersionFile(b, b.pathJoin(&.{ git_dir, "commondir" }))) |relative|
        std.fs.path.resolve(b.allocator, &.{ git_dir, relative }) catch @panic("OOM")
    else
        git_dir;
    if (readVersionFile(b, b.pathJoin(&.{ common_dir, ref_name }))) |commit| return shortCommit(commit);
    const packed_refs = readVersionFile(b, b.pathJoin(&.{ common_dir, "packed-refs" })) orelse return "no-git";
    var lines = std.mem.splitScalar(u8, packed_refs, '\n');
    while (lines.next()) |line| {
        const space = std.mem.findScalar(u8, line, ' ') orelse continue;
        if (std.mem.eql(u8, line[space + 1 ..], ref_name)) return shortCommit(line[0..space]);
    }
    return "no-git";
}

fn readVersionFile(b: *std.Build, path: []const u8) ?[]const u8 {
    const cwd = std.Io.Dir.cwd();
    const stat = cwd.statFile(b.graph.io, path, .{}) catch |err| switch (err) {
        error.FileNotFound => {
            dependOnExistingParentDirectory(b, path);
            return null;
        },
        else => std.debug.panic("cannot inspect Git metadata {s}: {t}", .{ path, err }),
    };
    if (stat.kind != .file) {
        std.debug.panic("expected regular Git metadata file: {s}", .{path});
    }
    b.dependOnFileContents(b.graph.cwdRelativePath(path));
    const contents = cwd.readFileAlloc(b.graph.io, path, b.allocator, .limited(1024 * 1024)) catch return null;
    return std.mem.trim(u8, contents, " \n\r\t");
}

/// Zig 0.17 cannot record contents of a missing configure input. Watching its
/// nearest existing directory's entries detects ordinary creation/deletion
/// without poisoning every build. Stock Zig still trusts cached stat data.
fn dependOnExistingParentDirectory(b: *std.Build, path: []const u8) void {
    const cwd = std.Io.Dir.cwd();
    var parent = std.fs.path.dirname(path) orelse ".";
    while (true) {
        const stat = cwd.statFile(b.graph.io, parent, .{}) catch |err| switch (err) {
            error.FileNotFound => {
                parent = std.fs.path.dirname(parent) orelse
                    std.debug.panic("no existing directory for Git metadata dependency: {s}", .{path});
                continue;
            },
            else => std.debug.panic("cannot inspect Git metadata parent {s}: {t}", .{ parent, err }),
        };
        if (stat.kind != .directory) std.debug.panic("Git metadata parent is not a directory: {s}", .{parent});
        b.dependOnDirectoryContents(b.graph.cwdRelativePath(parent));
        return;
    }
}

fn shortCommit(commit: []const u8) []const u8 {
    if (commit.len != 40 and commit.len != 64) return "no-git";
    for (commit) |char| if (!std.ascii.isHex(char)) return "no-git";
    return commit[0..8];
}

/// The `compiler_version` string a binary built at `mode` reports at runtime.
///
/// Mirrors the `@import("builtin").mode` switch in the generated build_options
/// module (see where `compiler_version` is assembled in build()). Needed when
/// one binary has to predict another's version, because the build-mode prefix
/// is resolved at each binary's own compile time rather than here.
fn compilerVersionForMode(b: *std.Build, mode: std.builtin.OptimizeMode, compiler_version_git: []const u8) []const u8 {
    return b.fmt("{s}-{s}", .{
        switch (mode) {
            .debug => "debug",
            .safe => "release-safe",
            .fast => "release-fast",
            .small => "release-small",
        },
        compiler_version_git,
    });
}

/// The platforms that link `cross_target`'s glibc stub: the ones it names,
/// or else `int` and `str`, which list the other glibc targets.
fn glibcStubPlatforms(cross_target: CrossTarget) []const []const u8 {
    return cross_target.platforms orelse &.{ "int", "str" };
}

/// Generate glibc stubs at build time for cross-compilation
///
/// This is a minimal implementation that generates essential symbols needed for basic
/// cross-compilation to glibc targets. It creates assembly stubs with required symbols
/// like __libc_start_main, abort, getauxval, and _IO_stdin_used.
///
/// Future work: Parse Zig's abilists file to generate comprehensive
/// symbol coverage with proper versioning (e.g., symbol@@GLIBC_2.17). The abilists
/// contains thousands of glibc symbols across different versions and architectures
/// that could provide more complete stub coverage for complex applications.
fn generateGlibcStub(b: *std.Build, cross_target: CrossTarget) ?*Step.WriteFile {
    const target = b.resolveTargetQuery(cross_target.query);
    const target_name = cross_target.name;

    // Generate assembly stub with comprehensive symbols using the new build module
    var assembly_buf = std.ArrayList(u8).empty;
    defer assembly_buf.deinit(b.allocator);

    var aw = std.Io.Writer.Allocating.fromArrayList(b.allocator, &assembly_buf);
    const target_arch = target.result.cpu.arch;

    glibc_stub_build.generateComprehensiveStub(&aw.writer, target_arch) catch |err| {
        std.log.warn("Failed to generate comprehensive stub assembly for {s}: {}, using minimal ELF", .{ target_name, err });
        // Fall back to minimal ELF
        const arch = target.result.cpu.arch;
        const stub_content = if (arch == .aarch64)
            createMinimalElf(0xB7)
        else if (arch == .x86_64)
            createMinimalElf(0x3E)
        else
            return null;

        const write_stub = b.addWriteFiles();
        const libc_so_6 = write_stub.add("libc.so.6", stub_content);
        const libc_so = write_stub.add("libc.so", stub_content);

        const copy_stubs = b.addWriteFiles();
        for (glibcStubPlatforms(cross_target)) |platform| {
            test_fixtures.copy(copy_stubs, libc_so_6, b.pathJoin(&.{ "test", platform, "platform/targets", target_name, "libc.so.6" }));
            test_fixtures.copy(copy_stubs, libc_so, b.pathJoin(&.{ "test", platform, "platform/targets", target_name, "libc.so" }));
        }
        copy_stubs.step.dependOn(&write_stub.step);

        return copy_stubs;
    };

    // Write the assembly file to the targets directory
    const write_stub = b.addWriteFiles();
    assembly_buf = aw.toArrayList();
    const asm_file = write_stub.add("libc_stub.s", assembly_buf.items);

    // Compile the assembly into a proper shared library using Zig's build system
    const libc_stub = glibc_stub_build.compileAssemblyStub(b, asm_file, target, .small);

    // Copy the generated files to all platforms that use glibc targets
    const copy_stubs = b.addWriteFiles();

    for (glibcStubPlatforms(cross_target)) |platform| {
        test_fixtures.copy(copy_stubs, libc_stub.getEmittedBin(), b.pathJoin(&.{ "test", platform, "platform/targets", target_name, "libc.so.6" }));
        test_fixtures.copy(copy_stubs, libc_stub.getEmittedBin(), b.pathJoin(&.{ "test", platform, "platform/targets", target_name, "libc.so" }));
        test_fixtures.copy(copy_stubs, asm_file, b.pathJoin(&.{ "test", platform, "platform/targets", target_name, "libc_stub.s" }));
    }
    copy_stubs.step.dependOn(&libc_stub.step);
    copy_stubs.step.dependOn(&write_stub.step);

    return copy_stubs;
}

/// Create a minimal ELF shared object for the machine with ELF id `e_machine`
/// (`EM_AARCH64` or `EM_X86_64`).
fn createMinimalElf(comptime e_machine: u8) []const u8 {
    return &[_]u8{
        // ELF Header (64 bytes)
        0x7F, 'E', 'L', 'F', // e_ident[EI_MAG0..3] - ELF magic
        2, // e_ident[EI_CLASS] - ELFCLASS64
        1, // e_ident[EI_DATA] - ELFDATA2LSB (little endian)
        1, // e_ident[EI_VERSION] - EV_CURRENT
        0, // e_ident[EI_OSABI] - ELFOSABI_NONE
        0, // e_ident[EI_ABIVERSION]
        0, 0, 0, 0, 0, 0, 0, // e_ident[EI_PAD] - padding
        0x03, 0x00, // e_type - ET_DYN (shared object)
        e_machine, 0x00, // e_machine
        0x01, 0x00, 0x00, 0x00, // e_version - EV_CURRENT
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, // e_entry (not used for shared obj)
        0x40, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, // e_phoff - program header offset
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, // e_shoff - section header offset
        0x00, 0x00, 0x00, 0x00, // e_flags
        0x40, 0x00, // e_ehsize - ELF header size
        0x38, 0x00, // e_phentsize - program header entry size
        0x01, 0x00, // e_phnum - number of program headers
        0x40, 0x00, // e_shentsize - section header entry size
        0x00, 0x00, // e_shnum - number of section headers
        0x00, 0x00, // e_shstrndx - section header string table index

        // Program Header (56 bytes) - PT_LOAD
        0x01, 0x00, 0x00, 0x00, // p_type - PT_LOAD
        0x05, 0x00, 0x00, 0x00, // p_flags - PF_R | PF_X
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, // p_offset
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, // p_vaddr
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, // p_paddr
        0x78, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, // p_filesz
        0x78, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, // p_memsz
        0x00, 0x10, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, // p_align
    };
}

fn runLlvmConfig(b: *std.Build, program: []const u8, argument: []const u8) []const u8 {
    b.graph.poisonCache();
    const result = std.process.run(b.allocator, b.graph.io, .{ .argv = &.{ program, argument } }) catch @panic("llvm-config could not run");
    if (result.term != .exited or result.term.exited != 0) @panic("llvm-config failed");
    return std.mem.trimEnd(u8, result.stdout, "\n");
}

const CompilerIdentityOutput = struct {
    path: std.Build.LazyPath,
    /// Non-null when `-Dincremental=true` writes to a stable local-cache path
    /// so persistent `--watch` compiler processes observe updated hashes live.
    step: ?*Step,
};

/// Compiler application caches use content identity, including dirty sources.
/// Compilation never deletes another compiler's application cache.
fn compilerIdentityFile(b: *std.Build, source: DependencySource, tracy_path: ?[]const u8, stable_watch_output: bool, semantic_options: []const []const u8) ?CompilerIdentityOutput {
    // ReleaseFast on purpose. The tool hashes the Zig lib directory and every
    // compiler source, and the source run repeats on each source edit: the two
    // runs take about 2 s this way and 11 s as a Debug build, which is more
    // than Debug saves in compile time even on a cold cache.
    const tool = b.addExecutable(.{
        .name = "compiler_identity",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/build/compiler_identity.zig"),
            .target = hostToolTarget(b, .fast),
            .optimize = .fast,
        }),
    });
    // Stage `src/` and `vendor/` at make time (never configure-time
    // `dependOnDirectoryContents`), so `zig build --watch` does not reconfigure
    // and kill live incremental compiler processes on every source edit.
    // Omit `include_extensions` on `addCopyDirectory` because Zig 0.17's
    // `WriteFile` skips registering subdirectory watches when
    // `include_extensions` is set; `compiler_identity` filters extensions via
    // `--root-ext` instead.
    const inputs = b.addWriteFiles();
    _ = inputs.addCopyDirectory(b.path("src"), "src", .{});
    _ = inputs.addCopyDirectory(b.path("vendor"), "vendor", .{});
    // Zig's executable and version do not identify a locally modified standard
    // library. Its independent cached stage tracks all contents, including an
    // explicit --zig-lib, and is reused when production sources change.
    const toolchain_inputs = b.addWriteFiles();
    _ = toolchain_inputs.addCopyDirectory(std.Build.LazyPath.zig_lib, "lib", .{});
    const toolchain_digest = compilerInputDigest(b, tool, toolchain_inputs.getDirectory(), "toolchain_identity.zig");
    // Source dependency archives are pinned by this manifest; content of
    // repository-local dependencies above participates directly as well.
    _ = inputs.addCopyFile(b.path("build.zig"), "build.zig");
    _ = inputs.addCopyFile(b.path("build.zig.zon"), "build.zig.zon");
    // A production edit must not recopy or rehash an unchanged, potentially
    // multi-gigabyte dependency bundle. Only intrinsic dependency contents feed
    // this stage; modes, targets and semantic options feed the final identity.
    const dependency_inputs = b.addWriteFiles();
    var has_dependency_inputs = false;
    if (tracy_path) |path| {
        if (!isImmutableNixStorePath(path)) {
            _ = dependency_inputs.addCopyDirectory(b.graph.cwdRelativePath(path).path(b, "public"), "tracy/public", .{});
            has_dependency_inputs = true;
        }
    }
    switch (source) {
        .local_bundle, .custom_llvm => |path| {
            if (!isImmutableNixStorePath(path)) {
                const root = b.graph.cwdRelativePath(path);
                _ = dependency_inputs.addCopyDirectory(root.path(b, "include"), "include", .{});
                _ = dependency_inputs.addCopyDirectory(root.path(b, "lib"), "lib", .{});
                has_dependency_inputs = true;
            }
        },
        .system_llvm => {
            const paths = llvmPaths(b, b.graph.host, source);
            _ = dependency_inputs.addCopyDirectory(paths.include, "include", .{});
            _ = dependency_inputs.addCopyDirectory(paths.lib, "lib", .{});
            has_dependency_inputs = true;
        },
        .downloaded_bundle => {},
    }
    const run = compilerIdentityRun(b, tool, inputs.getDirectory());
    for ([_][]const u8{ ".zig", ".roc", ".c", ".cpp", ".h", ".S", ".s", ".tbd", ".json" }) |ext| {
        run.addArgs(&.{ "--root-ext", "src", ext });
    }
    for ([_][]const u8{ ".zig", ".roc", ".c", ".cpp", ".h", ".S", ".s", ".zon" }) |ext| {
        run.addArgs(&.{ "--root-ext", "vendor", ext });
    }
    for (compiler_identity_test_directories) |dir| run.addArgs(&.{ "--exclude-dir", dir });
    for (compiler_identity_test_files) |file| run.addArgs(&.{ "--exclude-file", file });
    run.addArgs(&.{ "--file", "toolchain-contents" });
    run.addFileArg(toolchain_digest);
    if (has_dependency_inputs) {
        const dependency_digest = compilerInputDigest(b, tool, dependency_inputs.getDirectory(), "dependency_identity.zig");
        run.addArgs(&.{ "--file", "dependency-contents" });
        run.addFileArg(dependency_digest);
    }
    for (semantic_options) |option| run.addArgs(&.{ "--option", option });
    switch (source) {
        .local_bundle, .custom_llvm => |path| {
            if (isImmutableNixStorePath(path)) run.addArgs(&.{ "--option", b.fmt("immutable-dependencies={s}", .{path}) });
        },
        .downloaded_bundle, .system_llvm => {},
    }
    if (tracy_path) |path| {
        if (isImmutableNixStorePath(path)) run.addArgs(&.{ "--option", b.fmt("immutable-tracy={s}", .{path}) });
    }
    run.addArg("--output");
    if (stable_watch_output) {
        run.has_side_effects = true;
        run.addDirectoryArg2(.{ .relative = .{ .base = .local_cache } }, .{ .suffix = "/roc-incremental/compiler_identity.zig" });
        return .{
            .path = .{ .relative = .{ .base = .local_cache, .sub_path = "roc-incremental/compiler_identity.zig" } },
            .step = &run.step,
        };
    }
    return .{
        .path = run.addOutputFileArg("compiler_identity.zig"),
        .step = null,
    };
}

fn compilerIdentityRun(b: *std.Build, tool: *Step.Compile, sources: std.Build.LazyPath) *Step.Run {
    const run = b.addRunArtifact(tool);
    run.addArg("--source-root");
    run.addDirectoryArg(sources);
    run.addArg("--zig-exe");
    run.addFileArg(std.Build.LazyPath.zig_exe);
    return run;
}

fn compilerInputDigest(b: *std.Build, tool: *Step.Compile, sources: std.Build.LazyPath, name: []const u8) std.Build.LazyPath {
    const run = compilerIdentityRun(b, tool, sources);
    run.addArgs(&.{ "--option", b.fmt("input-stage={s}", .{name}), "--output" });
    return run.addOutputFileArg(name);
}

// These directories contain dedicated test sources. Imports from production
// files are confined to test blocks and private test helpers. Keep this list
// explicit: a new directory participates until its imports have been audited.
const compiler_identity_test_directories = [_][]const u8{
    "src/bump/test",
    "src/canonicalize/test",
    "src/check/test",
    "src/cli/test",
    "src/compile/test",
    "src/eval/test",
    "src/lsp/test",
    "src/machine_code_shim/test",
    "src/parse/test",
    "src/types/test",
};

// This entrypoint is imported only by the registered unit test runner. Its
// upstream TestFn ABI deliberately carries erased errors, unlike production.
const compiler_identity_test_files = [_][]const u8{
    "vendor/zig_test_runner.zig",
};

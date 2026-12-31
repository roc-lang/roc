//! Glue code generation for Roc platforms.
//!
//! This module handles the `roc glue` command, which generates host-language
//! binding code (e.g., Zig structs) from a platform's type information.
//!
//! The glue contract is targetless: the glue script input carries no concrete
//! `RocTarget`, OS, or architecture. Every ABI fact is emitted for both pointer
//! widths (`size32`/`size64`, `offset32`/`offset64`, ...) via explicit
//! dual-width layout store queries, or is width-independent (field order,
//! names, discriminants, refcount plans). ABI field lists are emitted in
//! committed layout order, which is identical at both widths with
//! non-decreasing offsets (asserted here). Generated bindings branch on host
//! pointer width only; concrete targets exist solely when compiling/running
//! things on this machine (the platform type collection and the glue script
//! itself).
//!
//! The pipeline:
//! 1. Parse platform header to extract hosted entries and type aliases
//! 2. Compile the platform via BuildEnv with a synthetic app, publishing checked artifacts
//! 3. Collect hosted functions and module type info from checked artifacts
//! 4. Build the glue input type table from artifact-owned checked type data
//! 5. Materialize the glue input as Roc C-ABI values
//! 6. Compile the glue spec through checked artifacts, lower to LIR, and run it with the requested backend

const std = @import("std");
const collections = @import("collections");
const builtin = @import("builtin");
const compiler_identity = @import("compiler_identity");
const Allocator = std.mem.Allocator;
const base = @import("base");
const parse = @import("parse");
const compile = @import("compile");
const check = @import("check");
const can = @import("can");
const reporting = @import("reporting");
const roc_target = @import("roc_target");
const layout = @import("layout");
const lir = @import("lir");
const GuardedList = lir.LirStore.GuardedList;
const llvm_compile = @import("llvm_compile");
const backend = @import("backend");

const ModuleEnv = can.ModuleEnv;
const BuildEnv = compile.BuildEnv;
const RocTarget = roc_target.RocTarget;
const CheckedArtifact = check.CheckedArtifact;
const CanonicalNameStore = check.CanonicalNames.CanonicalNameStore;
const CIR = can.CIR;

const builtins = @import("builtins");
const RocStr = builtins.str.RocStr;
const RocList = builtins.list.RocList;

const eval_mod = @import("eval");
const unbundle = @import("unbundle");

/// Backend used to execute the glue spec.
pub const GlueOpt = enum {
    dev,
    size,
    speed,
};

/// Arguments for glue code generation.
pub const GlueArgs = struct {
    glue_spec: []const u8,
    output_dir: []const u8,
    platform_path: []const u8,
    report_config: reporting.ReportingConfig,
    opt: GlueOpt = .dev,
    /// The host that loads the plugin `--opt=size|speed` compiles: callers
    /// pass the compiler's own architecture and pointer width.
    host_arch: std.Target.Cpu.Arch,
    host_ptr_bit_width: u16,
    specialization_strategy: base.SpecializationStrategy = .lss,
    no_cache: bool = false,
    /// Prebuilt plugin object from a `roc install`ed glue spec. When set, it
    /// is the only plugin considered: its stamp must verify, and a mismatch
    /// is an explicit error (reinstall), never a rebuild.
    installed_plugin_path: ?[]const u8 = null,
    /// The caller builds and loads the glue spec itself, from unit images
    /// (design.md "Unit-Image Glue Execution"), instead of this module
    /// compiling a plugin object. Asked for the generator only once the
    /// platform has been checked and its types collected.
    generator: ?GeneratorSource = null,
};

/// `roc_make_glue` in the `(ret_ptr, args_ptr)` convention: the result buffer,
/// then the address of the one `List(Types)` argument.
pub const GlueEntryFn = *const fn ([*]u8, ?*anyopaque) callconv(.c) void;

/// The host boundary of `roc_make_glue`: the committed layouts values cross
/// it at, and the named schemas that locate their fields and tags.
pub const GlueBoundary = struct {
    layouts: *const layout.Store,
    schemas: *const lir.CheckedPipeline.RuntimeValueSchemaStore,
    types_layout: layout.Idx,
    ret_layout: layout.Idx,
};

/// A glue spec loaded into this process, ready to call. Whatever `entry`
/// points into, and everything `boundary` borrows, outlives the copying of
/// the generator's result: returned values can borrow the generator's
/// immutable data.
pub const LoadedGenerator = struct {
    entry: GlueEntryFn,
    boundary: GlueBoundary,
};

/// A caller-owned glue spec, built and loaded when `load` is called. `load`
/// reports its own diagnostics.
pub const GeneratorSource = struct {
    context: *anyopaque,
    load: *const fn (context: *anyopaque) GlueError!LoadedGenerator,
};

/// Error types for glue generation operations.
pub const GlueError = error{
    GlueSpecNotFound,
    NotPlatformFile,
    FileNotFound,
    ParseFailed,
    PlatformPathResolution,
    TempDirCreation,
    BuildEnvInit,
    CompilationFailed,
    CodeTooLarge,
    DevBackendUnavailable,
    LlvmBackendUnavailable,
    GluePluginUnavailable,
    GluePluginStampMismatch,
    ModuleRetrieval,
    OutOfMemory,
    WriteFailed,
};

/// Print platform glue information for a platform's main.roc file using the checked-artifact pipeline.
/// Hosted function ordering comes from published `HostedProcTable` records.
pub fn rocGlue(gpa: Allocator, stderr: *std.Io.Writer, stdout: *std.Io.Writer, args: GlueArgs, std_io: std.Io) GlueError!void {
    rocGlueInner(gpa, stderr, stdout, args, std_io) catch |err| {
        (switch (err) {
            error.GlueSpecNotFound => printPath(gpa, stderr, "Error: Glue spec file not found: '{s}'\n", args.glue_spec, args.report_config),
            error.NotPlatformFile => blk: {
                printPath(gpa, stderr, "Error: '{s}' is not a platform file.\n", args.platform_path, args.report_config) catch {};
                break :blk stderr.print("The glue command only works with platform files.\n", .{});
            },
            error.FileNotFound => printPath(gpa, stderr, "Error: File not found: '{s}'\n", args.platform_path, args.report_config),
            error.ParseFailed => printPath(gpa, stderr, "Error: Failed to parse '{s}'\n", args.platform_path, args.report_config),
            error.PlatformPathResolution => stderr.print("Error: Could not resolve platform path\n", .{}),
            error.TempDirCreation => stderr.print("Error: Could not create temp directory\n", .{}),
            error.BuildEnvInit => stderr.print("Error: Failed to initialize build environment\n", .{}),
            error.CompilationFailed => stderr.print("Error: Compilation failed\n", .{}),
            error.CodeTooLarge => stderr.writeAll("Error: A function in the glue program compiles to more code than arm32's jumps reach, about 32 MiB. Split it into smaller functions.\n"),
            error.DevBackendUnavailable => stderr.print("Error: The dev backend is not available for this host.\n", .{}),
            error.LlvmBackendUnavailable => stderr.print(
                "Error: roc glue --opt={s} needs the LLVM backend, which does not support this {d}-bit {s} host. Leave out --opt to use the dev backend.\n",
                .{ @tagName(args.opt), args.host_ptr_bit_width, @tagName(args.host_arch) },
            ),
            error.GluePluginUnavailable => stderr.print("Error: Could not load the compiled glue plugin.\n", .{}),
            error.GluePluginStampMismatch => stderr.print("Error: The compiled glue plugin did not match this compiler.\n", .{}),
            error.ModuleRetrieval => stderr.print("Error: Failed to get compiled modules\n", .{}),
            error.OutOfMemory => stderr.print("Error: Out of memory\n", .{}),
            error.WriteFailed => stderr.print("Error: Write failed\n", .{}),
        }) catch {};
        return err;
    };
}

fn rocGlueInner(gpa: Allocator, stderr: *std.Io.Writer, stdout: *std.Io.Writer, args: GlueArgs, std_io: std.Io) GlueError!void {
    // Unless the caller supplies its own generator or an installed plugin is
    // given, the optimized levels compile the spec into an LLVM plugin below,
    // so a host that can't run LLVM's code in process is refused before any
    // work.
    if (args.generator == null and args.installed_plugin_path == null and args.opt != .dev) {
        try requireLlvmPluginHost(args.host_arch, args.host_ptr_bit_width);
    }

    // 0. Validate glue spec file exists
    std.Io.Dir.cwd().access(std_io, args.glue_spec, .{}) catch {
        return error.GlueSpecNotFound;
    };

    // 1. Parse the header to verify it's a platform file. Header parsing is
    // allowed here because it is parser-stage syntax handling, not post-check
    // semantic recovery.
    validatePlatformHeader(gpa, args.platform_path, std_io) catch |err| {
        return switch (err) {
            error.NotPlatformFile => error.NotPlatformFile,
            error.FileNotFound => error.FileNotFound,
            error.ParseFailed => error.ParseFailed,
            error.OutOfMemory,
            => error.ParseFailed,
        };
    };

    // 2. Compile the platform root relation-less. Glue consumes its declared
    // checked surface directly; it does not need app values satisfying `requires`.
    const platform_abs_path = std.Io.Dir.cwd().realPathFileAlloc(std_io, args.platform_path, gpa) catch {
        return error.PlatformPathResolution;
    };
    defer gpa.free(platform_abs_path);

    const cwd = std.Io.Dir.cwd().realPathFileAlloc(std_io, ".", gpa) catch {
        return error.BuildEnvInit;
    };
    defer gpa.free(cwd);
    // `.lss` is the strategy the platform's ABI layouts are lowered under
    // (`attachAbiLayouts`).
    var build_env = BuildEnv.init(gpa, .single_threaded, 1, RocTarget.detectNative(), cwd, std_io, .lss) catch {
        return error.BuildEnvInit;
    };
    defer build_env.deinit();
    // Glue caches by default like every other pipeline; --no-cache opts out.
    if (!args.no_cache) build_env.enableDefaultCacheManager(false) catch {
        return error.BuildEnvInit;
    };

    build_env.build(platform_abs_path) catch {
        _ = try build_env.renderDiagnostics(stderr, args.report_config);
        return error.CompilationFailed;
    };
    // Glue emits the platform's declared checked surface: its requires,
    // provides, and hosted sections and the types they name. A platform that
    // checking rejected has no such surface to emit—a hosted declaration its
    // header left out of the hosted section has no linker symbol for glue to
    // name—so stop on the diagnostics rendered here rather than reading a
    // surface checking already refused.
    const diagnostics = try build_env.renderDiagnostics(stderr, args.report_config);
    if (diagnostics.errors > 0) return error.CompilationFailed;

    const modules = build_env.getModulesInSerializationOrder(gpa) catch {
        return error.ModuleRetrieval;
    };
    defer gpa.free(modules);

    const hosted_indices = collectHostedProcGlobalIndices(gpa, modules) catch {
        return error.OutOfMemory;
    };
    defer gpa.free(hosted_indices);
    // 3. Collect platform module type information from checked artifacts.
    var collected_modules = std.ArrayList(CollectedModuleTypeInfo).empty;
    defer {
        for (collected_modules.items) |*mod_info| {
            mod_info.deinit(gpa);
        }
        collected_modules.deinit(gpa);
    }

    // Index every checked artifact by key so nominal representations can resolve
    // their declaration owners without reconstructing ownership from names.
    var artifacts_by_key = ArtifactKeyMap.init(gpa);
    defer artifacts_by_key.deinit();
    for (modules) |mod| {
        const artifact = mod.semantic.checked_artifact orelse continue;
        try artifacts_by_key.put(artifact.key.digest(), artifact);
    }

    var type_table = TypeTable.init(gpa, &artifacts_by_key);
    defer type_table.deinit();

    for (modules) |mod| {
        if (mod.is_platform_sibling or mod.is_platform_main) {
            const artifact = mod.semantic.checked_artifact orelse continue;
            type_table.clearVarMap();
            const collected = collectModuleTypeInfo(gpa, artifact, mod.name, hosted_indices, &type_table) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.UnresolvedByValue => return reportUnresolvedTypeVariable(stderr, &type_table),
            };
            if (collected) |mod_info| {
                var owned_mod_info = mod_info;
                errdefer owned_mod_info.deinit(gpa);
                try collected_modules.append(gpa, owned_mod_info);
            }
        }
    }

    // 4. Register provided exports from the platform main artifact's provided
    // export table. Application requirements are Roc-internal bindings that
    // never cross the host boundary, so they are not glue roots.
    var provides_entries = std.ArrayList(CollectedProvidesEntry).empty;
    defer {
        for (provides_entries.items) |entry| entry.deinit(gpa);
        provides_entries.deinit(gpa);
    }

    for (modules) |mod| {
        if (!mod.is_platform_main) continue;
        const artifact = mod.semantic.checked_artifact orelse return error.ModuleRetrieval;
        type_table.clearVarMap();

        try provides_entries.ensureUnusedCapacity(gpa, artifact.provided_exports.exports.items().len);
        for (artifact.provided_exports.exports.items()) |provided| {
            const source_name, const ffi_symbol = switch (provided) {
                .procedure => |procedure| .{ procedure.source_name, procedure.ffi_symbol },
                .data => |data| .{ data.source_name, data.ffi_symbol },
                // Glue runs only on modules that checked without errors.
                .checked_error => base.invariant("glue invariant violated: a provided export with no ABI reached glue", .{}),
            };
            type_table.boundary_value_name = artifact.canonical_names.exportNameText(source_name);
            defer type_table.boundary_value_name = null;
            const exported: CollectedProvidedExport = switch (provided) {
                .procedure => |procedure| .{ .procedure = type_table.providedProcedureSignature(artifact, procedure.checked_type) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.UnresolvedByValue => return reportUnresolvedTypeVariable(stderr, &type_table),
                } },
                .data => |data| .{ .data = type_table.getOrInsertRoot(artifact, data.checked_type) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.UnresolvedByValue => return reportUnresolvedTypeVariable(stderr, &type_table),
                } },
                .checked_error => base.invariant("glue invariant violated: a provided export with no ABI reached glue", .{}),
            };
            var entry = CollectedProvidesEntry{ .name = &.{}, .ffi_symbol = &.{}, .exported = exported };
            errdefer entry.deinit(gpa);
            entry.name = try gpa.dupe(u8, artifact.canonical_names.exportNameText(source_name));
            entry.ffi_symbol = try gpa.dupe(u8, artifact.canonical_names.externalSymbolNameText(ffi_symbol));
            provides_entries.appendAssumeCapacity(entry);
        }
        break;
    }

    type_table.attachAbiLayouts(&build_env) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.HostedFunctionNotBound => return error.CompilationFailed,
    };

    // 5. Take the caller's loaded glue spec, or compile it through checked
    // artifacts, lower it to LIR and load its plugin object.
    var runtime_env = eval_mod.RuntimeHostEnv.init(gpa);
    defer runtime_env.deinit();
    var spec: ?CompiledGlueSpec = null;
    defer if (spec) |*compiled| compiled.deinit(gpa);
    var plugin: ?BuiltGluePlugin = null;
    defer if (plugin) |built| built.deinit(gpa);
    var plugin_image: ?eval_mod.object_image.Image = null;
    defer if (plugin_image) |*image| image.deinit();
    var dev_code: ?*DevGlueCode = null;
    defer if (dev_code) |code| code.destroy();
    var installed: ?InstalledGlueSpec = null;
    defer if (installed) |*spec_plugin| spec_plugin.deinit(gpa);
    const generator: LoadedGenerator = if (args.generator) |source|
        try source.load(source.context)
    else loaded: {
        if (builtin.target.os.tag == .freestanding) return error.GluePluginUnavailable;
        // An installed plugin is already compiled, so its spec is only
        // checked; otherwise `--opt=dev` means the dev backend, and the
        // optimized levels mean LLVM.
        if (args.installed_plugin_path) |installed_path| {
            installed = .{};
            try installed.?.load(gpa, stderr, args, installed_path, std_io);
            break :loaded installed.?.generator();
        }
        spec = try compileGlueSpec(gpa, stderr, args.glue_spec, args.no_cache, args.report_config, args.specialization_strategy, std_io);
        const compiled = &spec.?;
        if (args.opt == .dev) {
            dev_code = try DevGlueCode.create(gpa, compiled);
            break :loaded .{ .entry = dev_code.?.entry(), .boundary = compiled.boundary() };
        }
        const stamp = gluePluginStamp(compiled.root_artifact.executableIdentity(), args.specialization_strategy);
        plugin = .{ .bytes = try buildGluePlugin(gpa, &compiled.lowered, .{
            .root = CheckedArtifact.loweringViewWithRelations(compiled.root_artifact, compiled.relation_artifacts),
            .imports = compiled.imported_artifacts,
        }, compiled.glue_proc, compiled.arg_layouts, stamp, args.opt, std_io) };
        plugin_image = try loadVerifiedGluePlugin(gpa, stderr, plugin.?, &stamp, true);
        const entry = plugin_image.?.lookup(GlueEntryFn, builtins.shim_symbols.roc_make_glue) orelse return error.GluePluginUnavailable;
        break :loaded .{ .entry = entry, .boundary = compiled.boundary() };
    };

    // 6. Construct List(Types) at the boundary's committed layout and call the generator.
    const glue_result = try runGenerator(gpa, stderr, generator, &runtime_env, collected_modules.items, provides_entries.items, &type_table);
    defer glue_result.deinit();

    if (glue_result.err_msg) |err_msg| {
        stderr.print("Glue spec error: {s}\n", .{err_msg}) catch {};
        return error.CompilationFailed;
    }

    const files = glue_result.files;
    if (files.len == 0) {
        stdout.print("Glue spec returned 0 files.\n", .{}) catch {};
        return;
    }

    // Each name is a file to create in the output directory, so every name
    // is checked before any file is written.
    for (files) |file| {
        if (!unbundle.isPortableFileName(file.name)) {
            stderr.print("Error: The glue spec returned the file name \"{s}\", which is not a plain file name. Each file name must name a file directly inside the output directory.\n", .{file.name}) catch {};
            return error.CompilationFailed;
        }
    }

    var output_dir = std.Io.Dir.cwd().createDirPathOpen(std_io, args.output_dir, .{}) catch {
        printPath(gpa, stderr, "Error: Could not create output directory: {s}\n", args.output_dir, args.report_config) catch {};
        return error.CompilationFailed;
    };
    defer output_dir.close(std_io);

    stdout.print("Glue spec returned {d} file(s):\n", .{files.len}) catch {};
    for (files) |file| {
        const file_path = std.fs.path.join(gpa, &.{ args.output_dir, file.name }) catch {
            return error.OutOfMemory;
        };
        defer gpa.free(file_path);

        output_dir.writeFile(std_io, .{
            .sub_path = file.name,
            .data = file.content,
        }) catch {
            printPath(gpa, stderr, "Error: Could not write file '{s}'\n", file_path, args.report_config) catch {};
            return error.CompilationFailed;
        };

        printPath(gpa, stdout, "  Wrote: {s}\n", file_path, args.report_config) catch {};
    }
}

/// A glue spec compiled through checked artifacts and lowered to LIR:
/// everything needed to build or invoke its plugin object. `lowered`,
/// `arg_layouts`, and `root_artifact` borrow from `build_env`, so deinit
/// tears down in reverse order.
const CompiledGlueSpec = struct {
    build_env: *BuildEnv,
    imported_artifacts: []check.CheckedArtifact.ImportedModuleView,
    relation_artifacts: []check.CheckedArtifact.ImportedModuleView,
    lir_roots: []check.CheckedModule.RootRequest,
    lowered: lir.CheckedPipeline.LoweredProgram,
    glue_proc: lir.LirProcSpecId,
    arg_layouts: []const layout.Idx,
    root_artifact: *const CheckedArtifact.CheckedModuleArtifact,

    /// The boundary this lowering committed for `roc_make_glue`.
    fn boundary(self: *const CompiledGlueSpec) GlueBoundary {
        return .{
            .layouts = &self.lowered.lir_result.layouts,
            .schemas = &self.lowered.runtime_value_schemas,
            .types_layout = self.arg_layouts[0],
            .ret_layout = self.lowered.lir_result.store.getProcSpec(self.glue_proc).ret_layout,
        };
    }

    fn deinit(self: *CompiledGlueSpec, gpa: Allocator) void {
        gpa.free(self.arg_layouts);
        self.lowered.deinit();
        gpa.free(self.lir_roots);
        gpa.free(self.relation_artifacts);
        gpa.free(self.imported_artifacts);
        self.build_env.deinit();
        gpa.destroy(self.build_env);
    }
};

/// A glue spec checked through the module cache: its checked modules and
/// the platform entrypoints they provide, with nothing lowered.
const CheckedGlueSpec = struct {
    build_env: *BuildEnv,
    imported_artifacts: []check.CheckedArtifact.ImportedModuleView,
    relation_artifacts: []check.CheckedArtifact.ImportedModuleView,
    lir_roots: []check.CheckedModule.RootRequest,
    root_artifact: *const CheckedArtifact.CheckedModuleArtifact,

    /// The module set a lowering of the spec's entrypoints reads.
    fn modules(self: *const CheckedGlueSpec) lir.CheckedPipeline.CheckedModuleSet {
        return .{
            .root = CheckedArtifact.loweringViewWithRelations(self.root_artifact, self.relation_artifacts),
            .imports = self.imported_artifacts,
        };
    }

    fn deinit(self: *CheckedGlueSpec, gpa: Allocator) void {
        gpa.free(self.lir_roots);
        gpa.free(self.relation_artifacts);
        gpa.free(self.imported_artifacts);
        self.build_env.deinit();
        gpa.destroy(self.build_env);
    }
};

/// Check a glue spec (an app on the compiler-owned glue platform),
/// rendering its diagnostics.
fn checkGlueSpec(
    gpa: Allocator,
    stderr: *std.Io.Writer,
    glue_spec: []const u8,
    no_cache: bool,
    report_config: reporting.ReportingConfig,
    specialization_strategy: base.SpecializationStrategy,
    std_io: std.Io,
) GlueError!CheckedGlueSpec {
    std.Io.Dir.cwd().access(std_io, glue_spec, .{}) catch {
        return error.GlueSpecNotFound;
    };

    const glue_spec_abs = std.Io.Dir.cwd().realPathFileAlloc(std_io, glue_spec, gpa) catch {
        return error.GlueSpecNotFound;
    };
    defer gpa.free(glue_spec_abs);

    const glue_cwd = std.Io.Dir.cwd().realPathFileAlloc(std_io, ".", gpa) catch {
        return error.BuildEnvInit;
    };
    defer gpa.free(glue_cwd);

    const build_env = gpa.create(BuildEnv) catch return error.OutOfMemory;
    errdefer gpa.destroy(build_env);
    build_env.* = BuildEnv.init(gpa, .single_threaded, 1, RocTarget.detectNative(), glue_cwd, std_io, specialization_strategy) catch {
        return error.BuildEnvInit;
    };
    errdefer build_env.deinit();
    if (!no_cache) build_env.enableDefaultCacheManager(false) catch {
        return error.BuildEnvInit;
    };

    build_env.build(glue_spec_abs) catch |err| {
        _ = try build_env.renderDiagnostics(stderr, report_config);
        return switch (err) {
            error.CodeTooLarge => error.CodeTooLarge,
            else => error.CompilationFailed,
        };
    };
    // A spec with errors does not say what files it means to generate.
    const diagnostics = try build_env.renderDiagnostics(stderr, report_config);
    if (diagnostics.errors > 0 or !build_env.executable_artifacts_finalized) {
        return error.CompilationFailed;
    }

    const root_artifact = build_env.executableRootCheckedArtifact();
    const imported_artifacts = build_env.collectImportedArtifactViews(gpa, root_artifact) catch {
        return error.OutOfMemory;
    };
    errdefer gpa.free(imported_artifacts);
    const relation_artifacts = build_env.collectRelationArtifactViews(gpa, root_artifact) catch {
        return error.OutOfMemory;
    };
    errdefer gpa.free(relation_artifacts);

    const lir_roots = lir.CheckedPipeline.selectPlatformEntrypointRoots(gpa, root_artifact.root_requests.runtimeRequests()) catch {
        return error.OutOfMemory;
    };
    return .{
        .build_env = build_env,
        .imported_artifacts = imported_artifacts,
        .relation_artifacts = relation_artifacts,
        .lir_roots = lir_roots,
        .root_artifact = root_artifact,
    };
}

/// Why a checked app is not a glue spec, reported against its path.
fn reportNotGlueSpec(gpa: Allocator, stderr: *std.Io.Writer, glue_spec: []const u8, report_config: reporting.ReportingConfig, comptime reason: []const u8) GlueError {
    printPath(gpa, stderr, "Error: '{s}' is not a glue spec: " ++ reason ++ "\n", glue_spec, report_config) catch {};
    return error.CompilationFailed;
}

const no_make_glue_reason = "its platform does not provide `" ++ builtins.shim_symbols.roc_make_glue ++ "`.";
const make_glue_arity_reason = "`" ++ builtins.shim_symbols.roc_make_glue ++ "` must take exactly one argument.";

/// Compile a glue spec (an app on the compiler-owned glue platform) and
/// lower it to LIR, ready for dev-backend or plugin codegen.
fn compileGlueSpec(
    gpa: Allocator,
    stderr: *std.Io.Writer,
    glue_spec: []const u8,
    no_cache: bool,
    report_config: reporting.ReportingConfig,
    specialization_strategy: base.SpecializationStrategy,
    std_io: std.Io,
) GlueError!CompiledGlueSpec {
    var checked_spec = try checkGlueSpec(gpa, stderr, glue_spec, no_cache, report_config, specialization_strategy, std_io);
    errdefer checked_spec.deinit(gpa);
    const build_env = checked_spec.build_env;
    const root_artifact = checked_spec.root_artifact;
    const imported_artifacts = checked_spec.imported_artifacts;
    const relation_artifacts = checked_spec.relation_artifacts;
    const lir_roots = checked_spec.lir_roots;

    // The width the glue *script* executes at on this machine. This is a runner
    // implementation detail: the emitted ABI facts inside the Types payload were
    // already fixed by attachAbiLayouts querying both widths explicitly.
    const script_target_usize = base.target.TargetUsize.native;
    var lowered = lir.CheckedPipeline.lowerCheckedModulesToLir(
        gpa,
        .{
            .root = CheckedArtifact.loweringViewWithRelations(root_artifact, relation_artifacts),
            .imports = imported_artifacts,
        },
        .{ .requests = lir_roots },
        .{
            .target_usize = script_target_usize,
            .specialization_strategy = specialization_strategy,
        },
    ) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.HostedFunctionNotBound => return error.CompilationFailed,
    };
    errdefer lowered.deinit();

    // Any app is a well-formed program, but only one whose platform provides
    // `roc_make_glue` over one argument is a glue spec.
    const glue_proc = selectGlueSpecRootProc(root_artifact, &lowered, builtins.shim_symbols.roc_make_glue) orelse
        return reportNotGlueSpec(gpa, stderr, glue_spec, report_config, no_make_glue_reason);

    const arg_layouts = argLayoutsForProc(gpa, &lowered.lir_result.store, glue_proc) catch {
        return error.OutOfMemory;
    };
    errdefer gpa.free(arg_layouts);
    if (arg_layouts.len != 1) return reportNotGlueSpec(gpa, stderr, glue_spec, report_config, make_glue_arity_reason);

    return .{
        .build_env = build_env,
        .imported_artifacts = imported_artifacts,
        .relation_artifacts = relation_artifacts,
        .lir_roots = lir_roots,
        .lowered = lowered,
        .glue_proc = glue_proc,
        .arg_layouts = arg_layouts,
        .root_artifact = root_artifact,
    };
}

/// Print a message naming `path`, spelled relative to the working directory.
fn printPath(
    gpa: Allocator,
    writer: *std.Io.Writer,
    comptime fmt: []const u8,
    path: []const u8,
    config: reporting.ReportingConfig,
) (Allocator.Error || std.Io.Writer.Error)!void {
    const display_path = try reporting.displayPath(gpa, path, config.source_path_base);
    defer gpa.free(display_path);
    try writer.print(fmt, .{display_path});
}

/// Compile a glue spec and write its stamped plugin object to `output_path`.
/// `roc install` uses this so installed glue specs ship a prebuilt plugin
/// that `roc glue <shorthand>` loads without compiling on the fly. `.dev`
/// compiles it with the dev backend, and the optimized levels with LLVM.
/// Prints its own diagnostics like `rocGlue` does.
pub fn buildGlueSpecPluginFile(
    gpa: Allocator,
    stderr: *std.Io.Writer,
    glue_spec: []const u8,
    output_path: []const u8,
    opt: GlueOpt,
    host_arch: std.Target.Cpu.Arch,
    host_ptr_bit_width: u16,
    report_config: reporting.ReportingConfig,
    std_io: std.Io,
) GlueError!void {
    buildGlueSpecPluginFileInner(gpa, stderr, glue_spec, output_path, opt, host_arch, host_ptr_bit_width, report_config, std_io) catch |err| {
        (switch (err) {
            error.GlueSpecNotFound => printPath(gpa, stderr, "Error: Glue spec file not found: '{s}'\n", glue_spec, report_config),
            error.BuildEnvInit => stderr.print("Error: Failed to initialize build environment\n", .{}),
            error.CompilationFailed => stderr.print("Error: Compilation failed\n", .{}),
            error.CodeTooLarge => stderr.writeAll("Error: A function in the glue program compiles to more code than arm32's jumps reach, about 32 MiB. Split it into smaller functions.\n"),
            error.LlvmBackendUnavailable => stderr.print(
                "Error: Building a glue plugin with --opt={s} needs the LLVM backend, which does not support this {d}-bit {s} host.\n",
                .{ @tagName(opt), host_ptr_bit_width, @tagName(host_arch) },
            ),
            error.OutOfMemory => stderr.print("Error: Out of memory\n", .{}),
            error.WriteFailed => stderr.print("Error: Write failed\n", .{}),
            error.DevBackendUnavailable,
            error.FileNotFound,
            error.GluePluginStampMismatch,
            error.GluePluginUnavailable,
            error.ModuleRetrieval,
            error.NotPlatformFile,
            error.ParseFailed,
            error.PlatformPathResolution,
            error.TempDirCreation,
            => stderr.print("Error: {s}\n", .{@errorName(err)}),
        }) catch {};
        return err;
    };
}

fn buildGlueSpecPluginFileInner(
    gpa: Allocator,
    stderr: *std.Io.Writer,
    glue_spec: []const u8,
    output_path: []const u8,
    opt: GlueOpt,
    host_arch: std.Target.Cpu.Arch,
    host_ptr_bit_width: u16,
    report_config: reporting.ReportingConfig,
    std_io: std.Io,
) GlueError!void {
    if (builtin.target.os.tag == .freestanding) return error.GluePluginUnavailable;
    if (opt != .dev) try requireLlvmPluginHost(host_arch, host_ptr_bit_width);

    var spec = try compileGlueSpec(gpa, stderr, glue_spec, false, report_config, InstalledGlueSpec.strategy, std_io);
    defer spec.deinit(gpa);

    const stamp = gluePluginStamp(spec.root_artifact.executableIdentity(), InstalledGlueSpec.strategy);
    const object = try buildGluePlugin(gpa, &spec.lowered, .{
        .root = CheckedArtifact.loweringViewWithRelations(spec.root_artifact, spec.relation_artifacts),
        .imports = spec.imported_artifacts,
    }, spec.glue_proc, spec.arg_layouts, stamp, opt, std_io);
    defer gpa.free(object);
    std.Io.Dir.cwd().writeFile(std_io, .{ .sub_path = output_path, .data = object }) catch return error.CompilationFailed;
}

const glue_plugin_stamp_magic = [8]u8{ 'R', 'O', 'C', 'P', 'L', 'G', '1', 0 };
const glue_plugin_abi_version: u32 = 2;
/// The symbol both backends export a plugin's stamp by.
const glue_plugin_stamp_symbol = "roc_plugin_stamp_v1";

const GluePluginKind = enum(u32) {
    glue = 1,
};

const GluePluginStampV1 = extern struct {
    magic: [8]u8,
    size: u32,
    kind: u32,
    abi_version: u32,
    /// Zero is reserved for plugin stamps created before strategy identity was explicit.
    specialization_strategy_tag: u32,
    target_hash: [32]u8,
    compiler_hash: [32]u8,
    glue_platform_hash: [32]u8,
    artifact_input_hash: [32]u8,
};

/// A glue plugin object ready to load.
const BuiltGluePlugin = struct {
    bytes: []u8,

    fn deinit(self: BuiltGluePlugin, allocator: Allocator) void {
        allocator.free(self.bytes);
    }
};

/// Marshal the collected platform types across `generator`'s boundary, call
/// it, report its `dbg` and failed `expect` output and any crash to `stderr`,
/// and copy the files it returns: Roc results can borrow immutable bytes
/// from the generator's image, whereas the caller owns the extracted files.
fn runGenerator(
    gpa: Allocator,
    stderr: *std.Io.Writer,
    generator: LoadedGenerator,
    runtime_env: *eval_mod.RuntimeHostEnv,
    collected_modules: []const CollectedModuleTypeInfo,
    provides_entries: []const CollectedProvidesEntry,
    type_table: *const TypeTable,
) GlueError!GlueResultFiles {
    const boundary = generator.boundary;
    const writer = GlueRocValueWriter{
        .layouts = boundary.layouts,
        .schemas = boundary.schemas,
        .roc_ops = runtime_env.get_ops(),
    };
    var types_list = constructTypesRocList(&writer, collected_modules, provides_entries, type_table, boundary.types_layout);

    const ret_size_align = boundary.layouts.layoutSizeAlign(boundary.layouts.getLayout(boundary.ret_layout));
    const ret_alignment = std.mem.Alignment.fromByteUnits(ret_size_align.alignment.toByteUnits());
    const result_ptr = gpa.rawAlloc(ret_size_align.size, ret_alignment, @returnAddress()) orelse {
        return error.OutOfMemory;
    };
    const result_buf = result_ptr[0..ret_size_align.size];
    defer gpa.rawFree(result_buf, ret_alignment, @returnAddress());
    if (result_buf.len > 0) @memset(result_buf, 0);

    runtime_env.resetObservation();
    var crash_boundary = runtime_env.enterCrashBoundary();
    defer crash_boundary.deinit();

    const entered = builtins.in_process_host.enter(runtime_env.get_ops(), null);
    defer builtins.in_process_host.leave(entered);

    const GlueCall = struct {
        entry: GlueEntryFn,
        result: [*]u8,
        types: ?*anyopaque,

        fn call(self: *@This()) void {
            self.entry(self.result, self.types);
        }
    };
    var glue_call: GlueCall = .{ .entry = generator.entry, .result = result_buf.ptr, .types = @ptrCast(&types_list) };
    _ = try crash_boundary.run(GlueCall, &glue_call, GlueCall.call);

    // What the spec reported before it crashed is reported too.
    try writeHostEvents(stderr, runtime_env);
    switch (runtime_env.crashState()) {
        .did_not_crash => {},
        .crashed => |message| {
            stderr.print("Error running glue spec: crashed with message: {s}\n", .{message}) catch {};
            return error.CompilationFailed;
        },
    }
    return try extractGlueResult(gpa, &writer, result_buf.ptr, boundary.ret_layout);
}

/// A glue spec's whole lowered program compiled by the dev backend into this
/// process's executable memory, with its frozen data beside it: what a
/// `--opt=dev` glue run executes when its spec does not run from unit images.
/// Nothing here is persisted. It outlives the copying of the generator's
/// result, which can borrow the frozen data and static strings.
const DevGlueCode = if (backend.host_lir_codegen_available) struct {
    gpa: Allocator,
    static_data: []compile.static_data_exports.StaticDataExport,
    static_strings: backend.StaticStringData.Table,
    static_image: backend.StaticDataImage,
    executable: backend.ExecutableMemory,

    const Self = @This();

    fn create(gpa: Allocator, spec: *CompiledGlueSpec) GlueError!*Self {
        const lowered = &spec.lowered;
        const store = &lowered.lir_result.store;
        const static_data = compile.static_data_exports.buildStaticDataForWidth(gpa, .{
            .root = CheckedArtifact.loweringViewWithRelations(spec.root_artifact, spec.relation_artifacts),
            .imports = spec.imported_artifacts,
        }, lowered, base.target.TargetUsize.native, .{}) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.UnsupportedTarget => unreachable, // Glue executes at the supported native pointer width.
        };
        errdefer compile.static_data_exports.deinitStaticData(gpa, static_data);

        var static_strings = try backend.StaticStringData.build(gpa, store, backend.dev.LirCodeGenMod.host_lir_codegen_target);
        errdefer static_strings.deinit();
        var static_image = backend.StaticDataImage.init(gpa, static_data) catch |err| return frozenDataError(err);
        errdefer static_image.deinit();
        const addresses = static_image.lirValueAddresses(gpa, lowered.lir_result.static_data_values.items.len) catch |err| return frozenDataError(err);
        defer gpa.free(addresses);

        var codegen = try backend.HostLirCodeGen.initWithCapturePrefix(
            gpa,
            store,
            &lowered.lir_result.layouts,
            static_strings.view(),
            lowered.lir_result.erased_capture_prefix,
            roc_target.host_cpu.level(),
        );
        defer codegen.deinit();
        codegen.setNativeStaticData(addresses);
        try codegen.compileAllProcSpecs(store.getProcSpecs());
        const helpers = try backend.collectRequiredRcHelpers(gpa, static_data);
        defer gpa.free(helpers);
        try codegen.compileStaticDataRcHelpers(helpers);
        const wrapper = try codegen.generateEntrypointWrapper(
            builtins.shim_symbols.roc_make_glue,
            spec.glue_proc,
            spec.arg_layouts,
            store.getProcSpec(spec.glue_proc).ret_layout,
        );
        try codegen.finishImage();
        var executable = backend.ExecutableMemory.initWithEntryOffsetAndUnwindInfo(
            codegen.getGeneratedCode(),
            wrapper.offset,
            codegen.getUnwindFunctions(),
        ) catch return error.OutOfMemory;
        errdefer executable.deinit();

        const Resolver = struct {
            codegen: *const backend.HostLirCodeGen,
            executable: *const backend.ExecutableMemory,

            fn resolve(raw: ?*anyopaque, relocation: backend.StaticDataRelocation) ?usize {
                const self: *@This() = @ptrCast(@alignCast(raw.?));
                const address = @intFromPtr(self.executable.codePtr());
                if (relocation.rc_helper) |helper| return address + (self.codegen.compiledStaticDataRcHelperOffset(helper) orelse return null);
                const proc_id = relocation.procedure.get() orelse return null;
                return address + (self.codegen.compiledProcSymbol(proc_id) orelse return null).code_start;
            }
        };
        var resolver = Resolver{ .codegen = &codegen, .executable = &executable };
        static_image.resolveFunctionRelocations(.{ .context = &resolver, .resolve = Resolver.resolve }) catch |err| return frozenDataError(err);

        const self = try gpa.create(Self);
        self.* = .{
            .gpa = gpa,
            .static_data = static_data,
            .static_strings = static_strings,
            .static_image = static_image,
            .executable = executable,
        };
        return self;
    }

    /// The frozen graph is compiler output, so only allocation can fail.
    fn frozenDataError(err: backend.StaticDataImageError) Allocator.Error {
        return switch (err) {
            error.OutOfMemory => error.OutOfMemory,
            error.DuplicateStaticDataSymbol,
            error.InvalidStaticDataAlignment,
            error.InvalidStaticDataRelocation,
            error.MissingStaticDataSymbol,
            error.UnresolvedStaticFunction,
            => glueInvariant("invalid frozen data graph for a glue spec: {s}", .{@errorName(err)}),
        };
    }

    fn entry(self: *const Self) GlueEntryFn {
        return @ptrCast(@alignCast(self.executable.entryPtr()));
    }

    fn destroy(self: *Self) void {
        const gpa = self.gpa;
        self.executable.deinit();
        self.static_image.deinit();
        self.static_strings.deinit();
        compile.static_data_exports.deinitStaticData(gpa, self.static_data);
        gpa.destroy(self);
    }
} else struct {
    const Self = @This();

    fn create(_: Allocator, _: *CompiledGlueSpec) GlueError!*Self {
        return error.DevBackendUnavailable;
    }

    fn entry(_: *const Self) GlueEntryFn {
        unreachable; // `create` never returns one on a host without the dev backend
    }

    fn destroy(_: *Self) void {}
};

/// An installed glue spec: its prebuilt plugin object, loaded and verified
/// against the spec's checked modules, and the host boundary values cross
/// `roc_make_glue` under. The plugin was compiled at install time, so nothing
/// is lowered here: the stamp needs only the checked root's identity, and
/// the boundary is the entrypoint's (`BoxyEntrypointBoundary`), which commits
/// the host ABI layouts every strategy's entrypoint wrapper is compiled
/// against.
const InstalledGlueSpec = struct {
    checked_spec: ?CheckedGlueSpec = null,
    boundary: ?lir.CheckedPipeline.BoxyEntrypointBoundary = null,
    plugin: ?BuiltGluePlugin = null,
    image: ?eval_mod.object_image.Image = null,
    entry: ?GlueEntryFn = null,

    /// The strategy `buildGlueSpecPluginFile` builds and stamps plugins under.
    const strategy: base.SpecializationStrategy = .lss;

    fn load(self: *InstalledGlueSpec, gpa: Allocator, stderr: *std.Io.Writer, args: GlueArgs, installed_path: []const u8, std_io: std.Io) GlueError!void {
        self.checked_spec = try checkGlueSpec(gpa, stderr, args.glue_spec, args.no_cache, args.report_config, strategy, std_io);
        const checked_spec = &self.checked_spec.?;
        const request = for (checked_spec.lir_roots) |root| {
            const symbol = checked_spec.root_artifact.providedEntrypointName(root) orelse continue;
            if (std.mem.eql(u8, symbol, builtins.shim_symbols.roc_make_glue)) break root;
        } else return reportNotGlueSpec(gpa, stderr, args.glue_spec, args.report_config, no_make_glue_reason);
        self.boundary = try lir.CheckedPipeline.BoxyEntrypointBoundary.init(gpa, checked_spec.modules(), request, base.target.TargetUsize.native);
        if (self.boundary.?.argLayouts().len != 1) return reportNotGlueSpec(gpa, stderr, args.glue_spec, args.report_config, make_glue_arity_reason);

        const stamp = gluePluginStamp(checked_spec.root_artifact.executableIdentity(), strategy);
        self.plugin = .{ .bytes = readPluginFile(gpa, installed_path, std_io) orelse return error.GluePluginUnavailable };
        self.image = try loadVerifiedGluePlugin(gpa, stderr, self.plugin.?, &stamp, true);
        self.entry = self.image.?.lookup(GlueEntryFn, builtins.shim_symbols.roc_make_glue) orelse return error.GluePluginUnavailable;
    }

    fn generator(self: *const InstalledGlueSpec) LoadedGenerator {
        const boundary = &self.boundary.?;
        return .{
            .entry = self.entry.?,
            .boundary = .{
                .layouts = boundary.layouts(),
                .schemas = &boundary.runtime_value_schemas,
                .types_layout = boundary.argLayouts()[0],
                .ret_layout = boundary.retLayout(),
            },
        };
    }

    fn deinit(self: *InstalledGlueSpec, gpa: Allocator) void {
        if (self.image) |*image| image.deinit();
        if (self.plugin) |plugin| plugin.deinit(gpa);
        if (self.boundary) |*boundary| boundary.deinit();
        if (self.checked_spec) |*checked_spec| checked_spec.deinit(gpa);
    }
};

/// Refuses a glue plugin LLVM would compile for a host whose architecture and
/// pointer width it compiles no Roc procedures for.
fn requireLlvmPluginHost(host_arch: std.Target.Cpu.Arch, host_ptr_bit_width: u16) GlueError!void {
    if (!llvm_compile.MonoLlvmCodeGen.compilesProceduresFor(host_arch, host_ptr_bit_width)) return error.LlvmBackendUnavailable;
}

/// The bytes of a plugin object file, or null when it cannot be read.
fn readPluginFile(gpa: Allocator, path: []const u8, std_io: std.Io) ?[]u8 {
    return std.Io.Dir.cwd().readFileAlloc(std_io, path, gpa, .limited(256 * 1024 * 1024)) catch null;
}

/// Compile a lowered glue spec to a plugin object: with the dev backend at
/// `.dev`, and with LLVM at the optimized levels.
fn buildGluePlugin(
    gpa: Allocator,
    lowered: *lir.CheckedPipeline.LoweredProgram,
    modules: compile.static_data_exports.ModuleViews,
    glue_proc: lir.LirProcSpecId,
    arg_layouts: []const layout.Idx,
    stamp: GluePluginStampV1,
    opt: GlueOpt,
    std_io: std.Io,
) GlueError![]u8 {
    if (opt == .dev) return buildDevGluePlugin(gpa, lowered, modules, glue_proc, arg_layouts, stamp);

    // The plugin is compiled with LLVM for this host to load, and both
    // callers refuse a host LLVM compiles no procedures for.
    std.debug.assert(llvm_compile.MonoLlvmCodeGen.compilesProceduresFor(builtin.target.cpu.arch, builtin.target.ptrBitWidth()));

    // Saved generators cannot borrow this process's frozen-data addresses.
    // Materialize only when building, never when loading an installed object.
    const static_data = compile.static_data_exports.buildStaticDataForWidth(
        gpa,
        modules,
        lowered,
        base.target.TargetUsize.native,
        .{},
    ) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.UnsupportedTarget => unreachable, // Glue executes at the supported native pointer width.
    };
    defer compile.static_data_exports.deinitStaticData(gpa, static_data);

    const proc = lowered.lir_result.store.getProcSpec(glue_proc);
    const entrypoints = [_]llvm_compile.MonoLlvmCodeGen.Entrypoint{.{
        .symbol_name = builtins.shim_symbols.roc_make_glue,
        .proc = glue_proc,
        .arg_layouts = arg_layouts,
        .ret_layout = proc.ret_layout,
    }};
    var bitcode = generate: {
        var codegen = llvm_compile.MonoLlvmCodeGen.init(gpa, &lowered.lir_result.store);
        codegen.layout_store = &lowered.lir_result.layouts;
        codegen.plugin_stamp_bytes = std.mem.asBytes(&stamp);
        codegen.plugin_stamp_alignment = @alignOf(GluePluginStampV1);
        // Only a linked object's build marks its functions `minsize`,
        // which the size selection relies on.
        codegen.optimization = .speed;
        defer codegen.deinit();

        codegen.embed_static_data = true;
        try codegen.setStaticDataExports(static_data);
        const static_procs = try compile.static_data_exports.collectReferencedProcs(gpa, static_data);
        defer gpa.free(static_procs);
        codegen.static_data_procs = static_procs;

        break :generate codegen.generateEntrypointModule("roc_glue_plugin", entrypoints[0..]) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.CompilationFailed,
            error.UnsupportedLowLevel,
            => return error.CompilationFailed,
        };
    };
    defer bitcode.deinit();

    return llvm_compile.compileBitcodeModulesToObject(gpa, std_io, &.{bitcode.bitcode}, glueLlvmCompileOptions(opt)) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.BitcodeParseError,
        error.LinkFailed,
        error.LlvmModuleVerificationFailed,
        error.LlvmObjectEmitFailed,
        error.MissingBuiltinBitcode,
        error.ModuleLinkFailed,
        error.NoBitcodeModules,
        error.UnsupportedLlvmTriple,
        => return error.CompilationFailed,
    };
}

/// The dev backend's plugin object: the spec's whole program, its frozen data
/// and the stamp, with `roc_make_glue` exported in the `(ret_ptr, args_ptr)`
/// convention of `GlueEntryFn`.
fn buildDevGluePlugin(
    gpa: Allocator,
    lowered: *lir.CheckedPipeline.LoweredProgram,
    modules: compile.static_data_exports.ModuleViews,
    glue_proc: lir.LirProcSpecId,
    arg_layouts: []const layout.Idx,
    stamp: GluePluginStampV1,
) GlueError![]u8 {
    if (comptime !backend.host_lir_codegen_available) return error.DevBackendUnavailable;
    const target = roc_target.host_cpu.nativeTarget();
    const store = &lowered.lir_result.store;

    const static_data = try devPluginStaticData(gpa, lowered, modules, &stamp);
    var compiler = backend.ObjectFileCompiler.init(gpa);
    compiler.erased_capture_prefix = lowered.lir_result.erased_capture_prefix;
    compiler.internal_entrypoints = true;
    // The pieces take the static data, even on failure.
    var pieces = compiler.compileToPieces(store, &lowered.lir_result.layouts, &.{.{
        .symbol_name = builtins.shim_symbols.roc_make_glue,
        .proc = glue_proc,
        .arg_layouts = arg_layouts,
        .ret_layout = store.getProcSpec(glue_proc).ret_layout,
    }}, static_data, store.getProcSpecs(), target) catch |err| return devPluginError(err);
    defer pieces.deinit();
    var composed = compiler.composeObject(&.{&pieces}, target, .{ .roots = &.{} }) catch |err| return devPluginError(err);
    defer composed.deinit();
    return gpa.dupe(u8, composed.object_bytes);
}

/// The program's frozen data followed by the plugin's stamp, all owned by `gpa`.
fn devPluginStaticData(
    gpa: Allocator,
    lowered: *lir.CheckedPipeline.LoweredProgram,
    modules: compile.static_data_exports.ModuleViews,
    stamp: *const GluePluginStampV1,
) Allocator.Error![]compile.static_data_exports.StaticDataExport {
    const program_data = compile.static_data_exports.buildStaticDataForWidth(gpa, modules, lowered, base.target.TargetUsize.native, .{}) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.UnsupportedTarget => unreachable, // Glue executes at the supported native pointer width.
    };
    errdefer compile.static_data_exports.deinitStaticData(gpa, program_data);
    const symbol_name = try gpa.dupe(u8, glue_plugin_stamp_symbol);
    errdefer gpa.free(symbol_name);
    const bytes = try gpa.dupe(u8, std.mem.asBytes(stamp));
    errdefer gpa.free(bytes);
    const all = try gpa.realloc(program_data, program_data.len + 1);
    all[all.len - 1] = .{
        .symbol_name = symbol_name,
        .bytes = bytes,
        .alignment = @alignOf(GluePluginStampV1),
        .relocations = &.{},
        .is_global = true,
        .is_exported = true,
    };
    return all;
}

fn devPluginError(err: backend.dev.CompilationError) GlueError {
    return switch (err) {
        error.OutOfMemory => error.OutOfMemory,
        error.CodeTooLarge => error.CodeTooLarge,
        error.CodeGenerationFailed, error.NoEntrypoints, error.ObjectGenerationFailed, error.UnsupportedTarget => error.CompilationFailed,
    };
}

fn loadVerifiedGluePlugin(
    gpa: Allocator,
    stderr: *std.Io.Writer,
    plugin: BuiltGluePlugin,
    expected: *const GluePluginStampV1,
    report_errors: bool,
) GlueError!eval_mod.object_image.Image {
    var parse_arena = std.heap.ArenaAllocator.init(gpa);
    defer parse_arena.deinit();
    const parsed = eval_mod.object_image.parse(parse_arena.allocator(), plugin.bytes) catch |err|
        return gluePluginLoadFailed(stderr, err, report_errors);

    // The stamp is plain data, so it is compared before any of the plugin's
    // code is mapped, let alone run.
    const actual = parsed.globalBytes(glue_plugin_stamp_symbol, @sizeOf(GluePluginStampV1));
    if (actual == null or !std.mem.eql(u8, actual.?, std.mem.asBytes(expected))) {
        if (report_errors) {
            stderr.print("Error verifying the compiled glue plugin stamp: GluePluginStampMismatch\n", .{}) catch {};
        }
        return error.GluePluginStampMismatch;
    }

    return eval_mod.object_image.loadParsed(gpa, parsed) catch |err|
        return gluePluginLoadFailed(stderr, err, report_errors);
}

fn gluePluginLoadFailed(stderr: *std.Io.Writer, err: eval_mod.object_image.LoadError, report_errors: bool) GlueError {
    switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.UnsupportedObject,
        error.MalformedObject,
        error.UnsupportedRelocation,
        error.UndefinedSymbol,
        error.RelocationOutOfRange,
        error.MappingFailed,
        => {
            if (report_errors) {
                stderr.print("Error loading the compiled glue plugin: {s}\n", .{@errorName(err)}) catch {};
            }
            return error.GluePluginUnavailable;
        },
    }
}

fn glueLlvmCompileOptions(opt: GlueOpt) llvm_compile.CompileOptions {
    return .{
        .function_sections = false,
        .use_module_target_triple = true,
        .optimization = switch (opt) {
            .dev => unreachable, // buildGluePlugin compiles `.dev` with the dev backend
            .size => .Oz,
            .speed => .O3,
        },
        .debug = false,
        .target_ptr_width_bits = targetPtrWidthBits(base.target.TargetUsize.native),
        // The target machine names no CPU features, so LLVM assumes only its
        // default CPU for the triple, which has no SHA-256 instructions. The
        // UTF-8 kernel is the one that baseline CPU supports.
        .sha256_rounds = .portable,
        .utf8_kernel = builtins.utf8.Kernel.forCpu(std.Target.Cpu.baseline(builtin.cpu.arch, builtin.os)),
    };
}

fn targetPtrWidthBits(target_usize: base.target.TargetUsize) u8 {
    return @intCast(target_usize.size() * 8);
}

fn gluePluginStamp(
    executable_identity: [32]u8,
    specialization_strategy: base.SpecializationStrategy,
) GluePluginStampV1 {
    return .{
        .magic = glue_plugin_stamp_magic,
        .size = @sizeOf(GluePluginStampV1),
        .kind = @backingInt(GluePluginKind.glue),
        .abi_version = glue_plugin_abi_version,
        .specialization_strategy_tag = @as(u32, @backingInt(specialization_strategy)) + 1,
        .target_hash = hashTarget(),
        .compiler_hash = hashCompiler(),
        .glue_platform_hash = compile.compiler_platforms.sourceHash(.glue),
        .artifact_input_hash = executable_identity,
    };
}

// A plugin's stamp is data outside its code, so a plugin built for another
// compiler is refused before any of its code is mapped or run.
test "glue plugin stamp is data checked before loading" {
    if (builtin.target.os.tag == .freestanding) return error.SkipZigTest;
    const gpa = std.testing.allocator;
    var diagnostics = std.Io.Writer.Allocating.init(gpa);
    defer diagnostics.deinit();
    var spec = compileGlueSpec(gpa, &diagnostics.writer, "src/glue/src/DebugGlue.roc", true, reporting.ReportingConfig.initMarkdown(), .lss, std.testing.io) catch |err| {
        std.debug.print("{s}", .{diagnostics.written()});
        return err;
    };
    defer spec.deinit(gpa);
    for ([_]GlueOpt{ .dev, .size }) |opt| {
        if (opt != .dev and !llvm_compile.MonoLlvmCodeGen.compilesProceduresFor(builtin.target.cpu.arch, builtin.target.ptrBitWidth())) continue;
        try expectStampCheckedBeforeLoading(gpa, &spec, opt);
    }
}

const StampTestError = GlueError || eval_mod.object_image.LoadError || error{
    TestExpectedEqual,
    TestExpectedError,
    TestUnexpectedError,
    TestUnexpectedResult,
};

fn expectStampCheckedBeforeLoading(gpa: Allocator, spec: *CompiledGlueSpec, opt: GlueOpt) StampTestError!void {
    var diagnostics = std.Io.Writer.Allocating.init(gpa);
    defer diagnostics.deinit();
    const stamp = gluePluginStamp(spec.root_artifact.executableIdentity(), .lss);
    const plugin = BuiltGluePlugin{ .bytes = try buildGluePlugin(gpa, &spec.lowered, .{
        .root = CheckedArtifact.loweringViewWithRelations(spec.root_artifact, spec.relation_artifacts),
        .imports = spec.imported_artifacts,
    }, spec.glue_proc, spec.arg_layouts, stamp, opt, std.testing.io) };
    defer plugin.deinit(gpa);

    var arena = std.heap.ArenaAllocator.init(gpa);
    defer arena.deinit();
    const parsed = try eval_mod.object_image.parse(arena.allocator(), plugin.bytes);
    var stamp_symbols: usize = 0;
    for (parsed.symbols) |symbol| {
        if (!std.mem.eql(u8, symbol.name, glue_plugin_stamp_symbol)) continue;
        stamp_symbols += 1;
        try std.testing.expect(symbol.kind == .defined and symbol.global);
        const kind = parsed.sections[symbol.section].kind;
        // The dev backend can put constants in a section the loader maps writable.
        if (opt == .dev) {
            try std.testing.expect(kind != .code);
        } else {
            try std.testing.expectEqual(.readonly, kind);
        }
    }
    try std.testing.expectEqual(@as(usize, 1), stamp_symbols);
    const stamp_bytes = parsed.globalBytes(glue_plugin_stamp_symbol, @sizeOf(GluePluginStampV1)) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqualSlices(u8, std.mem.asBytes(&stamp), stamp_bytes);

    var image = try loadVerifiedGluePlugin(gpa, &diagnostics.writer, plugin, &stamp, false);
    defer image.deinit();
    try std.testing.expect(image.lookup(GlueEntryFn, builtins.shim_symbols.roc_make_glue) != null);
    const other_stamp = gluePluginStamp(spec.root_artifact.executableIdentity(), .boxy);
    try std.testing.expectError(error.GluePluginStampMismatch, loadVerifiedGluePlugin(gpa, &diagnostics.writer, plugin, &other_stamp, false));
}

fn hashTarget() [32]u8 {
    var hasher = std.crypto.hash.Blake3.init(.{});
    hashTaggedBytes(&hasher, "roc-target", RocTarget.detectNative().toName());
    hashTaggedBytes(&hasher, "cpu-arch", @tagName(builtin.target.cpu.arch));
    hashTaggedBytes(&hasher, "os", @tagName(builtin.target.os.tag));
    hashTaggedBytes(&hasher, "abi", @tagName(builtin.target.abi));
    hashTaggedBytes(&hasher, "endian", @tagName(builtin.target.cpu.arch.endian()));
    var ptr_width: [1]u8 = .{@sizeOf(usize) * 8};
    hashTaggedBytes(&hasher, "ptr-width", &ptr_width);
    var digest: [32]u8 = undefined;
    hasher.final(&digest);
    return digest;
}

fn hashCompiler() [32]u8 {
    var hasher = std.crypto.hash.Blake3.init(.{});
    const artifact_hash = compiler_identity.artifactHash();
    hashTaggedBytes(&hasher, "compiler-version", compiler_identity.compatibilityId());
    hashTaggedBytes(&hasher, "compiler-artifact-hash", &artifact_hash);
    var digest: [32]u8 = undefined;
    hasher.final(&digest);
    return digest;
}

fn hashTaggedBytes(hasher: *std.crypto.hash.Blake3, tag: []const u8, bytes: []const u8) void {
    hasher.update(tag);
    hasher.update(&[_]u8{0});
    var len_buf: [8]u8 = undefined;
    std.mem.writeInt(u64, &len_buf, @intCast(bytes.len), .little);
    hasher.update(&len_buf);
    hasher.update(bytes);
    hasher.update(&[_]u8{0});
}

fn writeHostEvents(stderr: *std.Io.Writer, runtime_env: *const eval_mod.RuntimeHostEnv) GlueError!void {
    for (runtime_env.events.items) |event| {
        switch (event) {
            .dbg => |msg| try stderr.print("[dbg] {s}\n", .{msg}),
            .expect_failed => |msg| try stderr.print("Expect failed: {s}\n", .{msg}),
            .crashed => {},
            .effect => unreachable, // glue never calls RuntimeHostEnv.recordEffect, the only producer of effect events
        }
    }
}

const HostedProcGlobalIndex = struct {
    artifact_key: CheckedArtifact.CheckedModuleArtifactKey,
    def_idx: can.CIR.Def.Idx,
    index: usize,
    /// The linker symbol the platform header's hosted section gave this
    /// declaration, empty when no platform bound it.
    symbol: []const u8,
};

fn checkedArtifactKeysEqual(
    a: CheckedArtifact.CheckedModuleArtifactKey,
    b: CheckedArtifact.CheckedModuleArtifactKey,
) bool {
    return std.mem.eql(u8, &a.bytes, &b.bytes);
}

/// Report the type table's recorded unresolved-type-variable error to stderr and
/// map it to a compilation failure, so `roc glue` exits nonzero with a message
/// naming the offending type instead of crashing on a missing committed layout.
fn reportUnresolvedTypeVariable(stderr: *std.Io.Writer, type_table: *const TypeTable) GlueError {
    const message = type_table.unresolved_error orelse
        "a glue-visible type has no committed memory layout because it holds an unresolved type variable by value";
    stderr.print("Error: {s}\n", .{message}) catch {};
    return error.CompilationFailed;
}

fn glueInvariant(comptime message: []const u8, args: anytype) noreturn {
    base.invariant("glue invariant violated: " ++ message, args);
}

fn hostedProcSortKey(
    allocator: Allocator,
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    hosted: CheckedArtifact.HostedProc,
) Allocator.Error![]const u8 {
    return try allocator.dupe(u8, hosted.orderKey(&artifact.hosted_procs));
}

fn hostedProcForDef(
    table: *const CheckedArtifact.HostedProcTable,
    def_idx: CIR.Def.Idx,
) ?CheckedArtifact.HostedProc {
    for (table.procs.items()) |proc| {
        if (proc.def_idx == def_idx) return proc;
    }
    return null;
}

/// The host dispatch slot of every hosted procedure the platform binds.
///
/// The platform header's `hosted` section is the authority for those slots, and
/// checking outputs it as the hosted binding table, so a slot is the binding's
/// position in that table. Post-check lowering emits the same number as each
/// hosted call's `dispatch_index`, so generated glue and compiled Roc index one
/// host-side table the same way.
fn collectHostedProcGlobalIndices(
    allocator: Allocator,
    modules: []const BuildEnv.CompiledModuleInfo,
) Allocator.Error![]HostedProcGlobalIndex {
    var indices = std.ArrayList(HostedProcGlobalIndex).empty;
    errdefer indices.deinit(allocator);

    if (platformArtifact(modules)) |platform| {
        const bindings = platform.hosted_bindings.bindings.items();
        try indices.ensureTotalCapacity(allocator, bindings.len);
        for (bindings, 0..) |binding, dispatch_index| {
            indices.appendAssumeCapacity(.{
                .artifact_key = .{ .bytes = binding.target_checked_module.bytes },
                .def_idx = binding.target_def,
                .index = dispatch_index,
                .symbol = platform.canonical_names.externalSymbolNameText(binding.external_symbol_name),
            });
        }
        return try indices.toOwnedSlice(allocator);
    }

    // No platform binds these declarations, so order them the way the lowerers
    // order an unbound catalog: by the procedure's deterministic order key.
    const Candidate = struct {
        artifact_key: CheckedArtifact.CheckedModuleArtifactKey,
        def_idx: can.CIR.Def.Idx,
        sort_key: []const u8,
    };
    var candidates = std.ArrayList(Candidate).empty;
    defer {
        for (candidates.items) |candidate| allocator.free(candidate.sort_key);
        candidates.deinit(allocator);
    }

    for (modules) |mod| {
        if (!(mod.is_platform_sibling or mod.is_platform_main)) continue;
        const artifact = mod.semantic.checked_artifact orelse continue;
        for (artifact.hosted_procs.procs.items()) |hosted| {
            try candidates.append(allocator, .{
                .artifact_key = artifact.key,
                .def_idx = hosted.def_idx,
                .sort_key = try hostedProcSortKey(allocator, artifact, hosted),
            });
        }
    }

    const SortContext = struct {
        pub fn lessThan(_: void, a: Candidate, b: Candidate) bool {
            return switch (std.mem.order(u8, a.sort_key, b.sort_key)) {
                .lt => true,
                .gt => false,
                .eq => @backingInt(a.def_idx) < @backingInt(b.def_idx),
            };
        }
    };
    std.mem.sort(Candidate, candidates.items, {}, SortContext.lessThan);

    try indices.ensureTotalCapacity(allocator, candidates.items.len);
    for (candidates.items, 0..) |candidate, i| {
        indices.appendAssumeCapacity(.{
            .artifact_key = candidate.artifact_key,
            .def_idx = candidate.def_idx,
            .index = i,
            .symbol = "",
        });
    }

    return try indices.toOwnedSlice(allocator);
}

/// The platform module among these, whose hosted bindings name every host
/// function and the linker symbol each one carries.
fn platformArtifact(
    modules: []const BuildEnv.CompiledModuleInfo,
) ?*const CheckedArtifact.CheckedModuleArtifact {
    for (modules) |mod| {
        const artifact = mod.semantic.checked_artifact orelse continue;
        if (artifact.module_identity.kind != .platform) continue;
        return artifact;
    }
    return null;
}

/// The platform's binding for a hosted declaration, identified the way the
/// binding table identifies it rather than by any name it goes under.
fn hostedBindingForDef(
    indices: []const HostedProcGlobalIndex,
    artifact_key: CheckedArtifact.CheckedModuleArtifactKey,
    def_idx: can.CIR.Def.Idx,
) ?HostedProcGlobalIndex {
    for (indices) |index| {
        if (index.def_idx == def_idx and checkedArtifactKeysEqual(index.artifact_key, artifact_key)) {
            return index;
        }
    }
    return null;
}

fn selectGlueSpecRootProc(
    root_artifact: *const CheckedArtifact.CheckedModuleArtifact,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    expected_ffi_symbol: []const u8,
) ?lir.LirProcSpecId {
    for (lowered.lir_result.root_procs.items, lowered.lir_result.root_metadata.items) |root_proc, metadata| {
        std.debug.assert(metadata.kind == .provided_export);
        std.debug.assert(metadata.abi == .platform and metadata.exposure == .exported);
        const root = root_artifact.lookupRootRequestByOrder(metadata.order) orelse
            glueInvariant("missing root request order {d}", .{metadata.order});
        const ffi_symbol = root_artifact.providedEntrypointName(root) orelse
            glueInvariant("provided export root has no published FFI symbol", .{});
        if (std.mem.eql(u8, ffi_symbol, expected_ffi_symbol)) return root_proc;
    }
    return null;
}

fn argLayoutsForProc(
    allocator: Allocator,
    store: *const lir.LirStore,
    proc_id: lir.LirProcSpecId,
) Allocator.Error![]layout.Idx {
    const proc = store.getProcSpec(proc_id);
    const arg_ids = store.getLocalSpan(proc.args);
    const arg_layouts = try allocator.alloc(layout.Idx, arg_ids.len);
    errdefer allocator.free(arg_layouts);

    for (0..arg_ids.len) |i| {
        const local_id = GuardedList.at(arg_ids, i);
        arg_layouts[i] = store.getLocal(local_id).layout_idx;
    }

    return arg_layouts;
}

/// Parse a file's header and validate that it is a platform file.
fn validatePlatformHeader(gpa: Allocator, platform_path: []const u8, std_io: std.Io) (Allocator.Error || error{ FileNotFound, ParseFailed, NotPlatformFile })!void {
    // Read source file
    var source = std.Io.Dir.cwd().readFileAlloc(std_io, platform_path, gpa, .unlimited) catch |err| switch (base.read_file_failure.kind(err)) {
        .file_not_found => return error.FileNotFound,
        .out_of_memory, .other => return error.ParseFailed,
    };
    source = base.source_utils.normalizeLineEndingsRealloc(gpa, source) catch {
        gpa.free(source);
        return error.OutOfMemory;
    };
    defer gpa.free(source);

    // Get module name from path
    const module_name = std.fs.path.stem(platform_path);

    // Create ModuleEnv
    var env = ModuleEnv.init(gpa, source) catch return error.OutOfMemory;
    defer env.deinit();

    env.common.source = source;
    env.module_name = module_name;
    env.common.calcLineStarts(gpa) catch return error.OutOfMemory;

    // Parse the source code
    var parse_ast = parse.file(gpa, &env.common) catch return error.ParseFailed;
    defer parse_ast.deinit();

    // Get the file header
    const file_node = parse_ast.store.getFile();
    const header = parse_ast.store.getHeader(file_node.header);

    // Check if this is a platform file
    if (header != .platform) return error.NotPlatformFile;
}

/// Collected module type information for glue generation
const CollectedModuleTypeInfo = struct {
    name: []const u8,
    main_type: []const u8,
    functions: std.ArrayList(CollectedFunctionInfo),
    hosted_functions: std.ArrayList(CollectedHostedFunctionInfo),

    const CollectedFunctionInfo = struct {
        name: []const u8,
        type_str: []const u8,
    };

    const CollectedRecordFieldInfo = struct {
        name: []const u8,
        type_str: []const u8,
    };

    const CollectedHostedFunctionInfo = struct {
        index: usize,
        ffi_symbol: []const u8,
        name: []const u8,
        type_str: []const u8,
        arg_fields: []const CollectedRecordFieldInfo,
        ret_fields: []const CollectedRecordFieldInfo,
        arg_type_ids: []const u64,
        ret_type_id: u64,
    };

    fn deinit(self: *CollectedModuleTypeInfo, gpa: std.mem.Allocator) void {
        gpa.free(self.name);
        gpa.free(self.main_type);
        for (self.functions.items) |f| {
            gpa.free(f.name);
            gpa.free(f.type_str);
        }
        self.functions.deinit(gpa);
        for (self.hosted_functions.items) |h| {
            gpa.free(h.ffi_symbol);
            gpa.free(h.name);
            gpa.free(h.type_str);
            for (h.arg_fields) |field| {
                gpa.free(field.name);
                gpa.free(field.type_str);
            }
            gpa.free(h.arg_fields);
            for (h.ret_fields) |field| {
                gpa.free(field.name);
                gpa.free(field.type_str);
            }
            gpa.free(h.ret_fields);
            if (h.arg_type_ids.len > 0) gpa.free(h.arg_type_ids);
        }
        self.hosted_functions.deinit(gpa);
    }
};

/// A `provides` entry and what its linker symbol exports.
const CollectedProvidesEntry = struct {
    name: []const u8,
    ffi_symbol: []const u8,
    exported: CollectedProvidedExport,

    fn deinit(self: CollectedProvidesEntry, gpa: Allocator) void {
        gpa.free(self.name);
        gpa.free(self.ffi_symbol);
        switch (self.exported) {
            .procedure => |signature| gpa.free(signature.arg_ids),
            .data => {},
        }
    }
};

/// The checked artifact's classification of a provided export. A procedure
/// is exported as a function whose natural C ABI takes its own arguments and
/// returns its own result, so its signature names their type entries. Data is
/// exported as a value of its type entry.
const CollectedProvidedExport = union(enum) {
    procedure: CollectedFunctionSignature,
    data: u64,
};

/// The type entries of a function's arguments and result. Each is a root: a
/// provided procedure's symbol takes and returns them directly, and a host
/// invoking a stored callable fills its argument buffer and reads its result
/// buffer with exactly these layouts.
const CollectedFunctionSignature = struct {
    arg_ids: []const u64,
    ret_id: u64,
};

/// Internal representation of a collected type for the type table.
///
/// A repr is purely structural: names, field/tag/element relationships, and
/// the kind of value. Every layout fact (sizes, alignments, offsets, field
/// order in memory, discriminants) lives in the entry's `CollectedAbiLayout`,
/// which `attachAbiLayouts` copies out of the compiler's committed layouts.
const CollectedTypeRepr = union(enum) {
    bool_,
    box: struct { inner_id: u64 },
    dec,
    f32_,
    f64_,
    i8_,
    i16_,
    i32_,
    i64_,
    i128_,
    u8_,
    u16_,
    u32_,
    u64_,
    u128_,
    u8x16,
    i8x16,
    u16x8,
    i16x8,
    u32x4,
    i32x4,
    u64x2,
    i64x2,
    str_,
    unit,
    list: struct { elem_id: u64 },
    /// A function value: one pointer to an erased-callable allocation, whose
    /// own layout is the same for every argument and result type. The
    /// signature names the argument and result entries a host needs to invoke
    /// the callable, when every one of them has a committed layout; it is
    /// null when the signature mentions a type the compiler cannot lay out
    /// standalone (an unresolved type variable, or a generic nominal's
    /// parameter inside its backing), in which case the host can only store
    /// the callable and hand it back to Roc.
    erased_callable: struct { signature: ?CollectedFunctionSignature },
    record: struct { name: []const u8, anonymous: bool, fields: []const CollectedRecordField },
    tag_union: struct { name: []const u8, tags: []const CollectedTagInfo },
    /// An opaque pointer target: a list element or box payload with no
    /// committed layout (see `ValuePosition`). `name` is its Roc type as
    /// written, for display only.
    unknown: struct { name: []const u8 },
};

const CollectedRecordField = struct {
    name: []const u8,
    /// Repointed to a box wrapper entry when the compiler boxed this slot.
    type_id: u64,
    original_index: u64,
    /// True for an unnamed nominal-record padding field (`_` / `_name`). The
    /// emitters render it as a fixed-size byte array (`[n]u8` in Zig,
    /// `uint8_t name[n]` in C) whose per-width byte counts come from the
    /// committed `AbiFieldLayout.size32`/`size64`, and skip it for refcount
    /// helpers. Zero-sized unnamed fields are layout markers only and are not
    /// collected. `type_id` is unused for padding fields.
    is_padding: bool = false,
};

const CollectedTagInfo = struct {
    name: []const u8,
    /// Repointed to box wrapper entries where the compiler boxed a payload slot.
    payload_ids: []u64,
};

/// The checked type behind one root glue entry, whose committed layout glue
/// asks the compiler for directly.
///
/// Roots are the types a host sees at the platform boundary: hosted function
/// arguments and results, provided procedure arguments and results, and
/// provided data. A function value reached from them is an
/// erased callable whose own layout does not depend on its signature, but a
/// host invoking it needs its argument and result layouts, so those are roots
/// too whenever the compiler can lay them out standalone (see
/// `TypeTable.convertFunc`). Every other glue type gets its layout from its
/// parent's committed layout during `attachAbiLayouts`, so a root is the only
/// place a checked type id crosses into the compiler's layout selection.
///
/// Authoritative sources:
/// - `CheckedModuleArtifact` owns checked type ids.
/// - `lir.Program.RequestedLayout` in `src/lir/program.zig` is the post-check
///   boundary that maps those checked ids to committed LIR layout ids.
const RootLayoutRequest = struct {
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    checked_type: CheckedArtifact.CheckedTypeId,
};

/// A child entry to attach together with the committed layout of the slot
/// that holds it, after `childSlotFor` has decided whether the slot needs a
/// box wrapper.
const ChildSlot = struct {
    entry: u64,
    layout_idx: layout.Idx,
};

const CollectedAbiSizeAlign = struct {
    size32: u64,
    alignment32: u64,
    size64: u64,
    alignment64: u64,
};

const CollectedAbiFieldLayout = struct {
    name: []const u8,
    type_id: u64,
    original_index: u64,
    is_padding: bool,
    offset32: u64,
    offset64: u64,
    size32: u64,
    alignment32: u64,
    size64: u64,
    alignment64: u64,
};

const CollectedAbiTagLayout = struct {
    name: []const u8,
    payload_ids: []const u64,
    payload_fields: []const CollectedAbiFieldLayout,
    discriminant: u64,
    payload_size32: u64,
    payload_alignment32: u64,
    payload_size64: u64,
    payload_alignment64: u64,
};

const CollectedAbiLayoutDetails = union(enum) {
    builtin,
    record: []const CollectedAbiFieldLayout,
    tag_union: struct {
        discriminant_size: u64,
        discriminant_offset32: u64,
        discriminant_offset64: u64,
        has_payload: bool,
        tags: []const CollectedAbiTagLayout,
    },
};

/// Exact ABI layout metadata emitted to Roc glue.
///
/// Authoritative sources:
/// - `src/layout/store.zig` owns committed sizes, alignments, offsets, tag
///   payload layouts, discriminant offsets, and refcountedness.
/// - `design.md` "Layout Selection" forbids glue from rediscovering those facts.
const CollectedAbiLayout = struct {
    size_align: CollectedAbiSizeAlign,
    contains_refcounted: bool,
    details: CollectedAbiLayoutDetails,
};

const CollectedTypeInfo = struct {
    repr: CollectedTypeRepr,
    /// Committed ABI facts, attached by `attachAbiLayouts` once the compiler
    /// has selected this entry's layout. Every entry has one before the type
    /// table is handed to a glue spec.
    abi: ?CollectedAbiLayout = null,
    /// Assigned by `assignHostRcPlans` once every entry has its layout.
    rc: HostRcPlan = .noop,
    /// Index of the first entry describing the same host type, assigned by
    /// `assignShapeIds`. Entries with equal shape ids agree on their repr,
    /// layout and ownership at every depth, so a generator emits one
    /// declaration for all of them, and two entries that share a name but not
    /// a shape id are different host types that need different names.
    shape_id: u64 = 0,
};

/// What a host that owns a value of a glue type has to do about the Roc
/// references inside it.
const HostRcPlan = enum {
    /// The value holds no Roc reference.
    noop,
    /// The value holds Roc references, and the host can release all of them.
    refcounted,
    /// The value holds a reference to an opaque heap target (a `Box` payload
    /// or `List` item with no committed layout), directly or through anything
    /// it owns. Releasing such a reference means tearing down the target and
    /// freeing an allocation whose header depends on the target's layout, and
    /// only compiled Roc code knows either. The host can move the value,
    /// retain it, and pass it back to Roc; it cannot release it.
    roc_released,
};

/// Maps checked artifact keys to artifacts. Populated once from the compiled
/// module list before collection so nominal representation refs can resolve
/// their declaration owners directly.
const ArtifactKeyMap = std.AutoHashMap(CheckedArtifact.CheckedModuleDigest, *const CheckedArtifact.CheckedModuleArtifact);

/// Where a checked type sits inside the value being converted.
///
/// A type held by value, including a boundary argument, result, or provided
/// value, must have a committed layout of its own, and so must everything it
/// holds by value in turn: record fields, tuple elements, tag payloads, and
/// nominal backings. Behind a heap indirection (a list element or a box
/// payload) the host only ever sees a pointer, so a type with no committed
/// layout is an opaque pointer target there. That covers a bare unresolved
/// variable and equally any aggregate holding one by value at any depth,
/// since one field of unknown size leaves the aggregate's size and every
/// later offset unknown. Each heap indirection decides this for its own
/// target, so a variable behind a further indirection inside a payload
/// (`Box({ items : List(model) })`) leaves that payload fully described.
const ValuePosition = enum {
    by_value,
    heap_indirect,
};

const TypeTableKey = struct {
    artifact_key: CheckedArtifact.CheckedModuleArtifactKey,
    checked_type: CheckedArtifact.CheckedTypeId,
};

/// Builds a type table from artifact-owned checked type payloads.
/// Error set for building the glue type table: allocation failures plus a
/// glue-visible type whose committed memory layout cannot be determined because
/// it still holds an unresolved (flex/rigid) type variable by value. The latter
/// is a user-facing glue error, not an internal invariant.
const TypeTableError = Allocator.Error || error{UnresolvedByValue};

const TypeTable = struct {
    entries: std.ArrayList(CollectedTypeInfo),
    var_map: std.AutoHashMap(TypeTableKey, u64),
    /// Declaration-formal -> application-argument substitutions for the nominal
    /// backing opening(s) in flight (issue #9983 / Option A): a nominal
    /// application carries no backing, so its ABI structure is the declaration's
    /// backing TEMPLATE with formals replaced by the application's args. Empty
    /// unless a backing is being opened. Bindings accumulate across nested opens.
    template_bindings: std.AutoHashMap(TypeTableKey, BoundSource),
    /// Non-zero while opening a backing; identifies the current open so its
    /// entries memoize separately from the global `var_map` and from sibling
    /// opens at different arguments (which convert to different structures).
    open_ctx: u32 = 0,
    next_open_ctx: u32 = 0,
    /// Stable open-context ids keyed by open identity (see `OpenCtxEntry`), so
    /// the same concrete backing opened at multiple use sites shares one
    /// context and its per-open entries deduplicate (a monotonic counter would
    /// mint duplicate anonymous structs that the ABI emitter can't reconcile).
    open_ctxs: std.ArrayList(OpenCtxEntry) = .empty,
    /// Per-open memo (keyed by open ctx + checked type) providing dedup for
    /// non-nominal declaration-space types while `var_map` is bypassed.
    open_memo: std.AutoHashMap(OpenMemoKey, u64),
    /// Nominal backings currently being opened, so a recursive backing
    /// reference to the same open identity resolves to the in-progress
    /// type-table entry instead of opening forever.
    active_opens: std.ArrayList(ActiveOpen) = .empty,
    gpa: std.mem.Allocator,
    /// Entries whose committed layout is requested from the compiler by
    /// checked type id, keyed by entry index in first-registration order; see
    /// `RootLayoutRequest`. Filled during conversion, consumed by
    /// `attachAbiLayouts`.
    roots: std.AutoArrayHashMapUnmanaged(u64, RootLayoutRequest) = .empty,
    /// Box wrapper entry per child entry, for slots the compiler boxed while
    /// the child's own layout stays by value (recursive-slot storage inside a
    /// recursive type group). One wrapper per child keeps every boxed slot of
    /// the same type on one entry.
    box_wrappers: std.AutoHashMapUnmanaged(u64, u64) = .empty,
    /// Lookup from checked artifact key to artifact. Borrowed; not owned by the
    /// type table.
    artifacts_by_key: *const ArtifactKeyMap,
    /// User-facing message for the first glue-visible type found to have no
    /// committed memory layout because it holds an unresolved (flex/rigid) type
    /// variable by value. Set alongside `error.UnresolvedByValue`; owned here
    /// and freed in `deinit`.
    unresolved_error: ?[]const u8 = null,
    /// Source-level name of the hosted or provided value whose
    /// signature is being converted, for that message. Borrowed from the
    /// caller for the duration of the conversion.
    boundary_value_name: ?[]const u8 = null,
    /// Depth of `convertFunc` speculations in flight. While non-zero, every
    /// memo insertion is journaled so a failed speculation can undo it.
    speculation_depth: u32 = 0,
    /// Memo keys inserted since the outermost speculation began, in order.
    speculation_log: std.ArrayList(SpeculationEntry) = .empty,

    /// A checked type resolved through the active formal bindings: the artifact
    /// and checked type to actually convert (an application argument for a
    /// declaration formal, or the input unchanged).
    const BoundSource = struct {
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
        /// For a formal binding, the context of the backing opening that
        /// established it: the context its argument is read in. 0 for a
        /// binding made outside any opening.
        bound_in: u32 = 0,
    };

    const BoundRecordField = struct {
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        field: CheckedArtifact.CheckedRecordField,
    };

    const HostedFunctionTypeMetadata = struct {
        arg_fields: []const CollectedModuleTypeInfo.CollectedRecordFieldInfo,
        ret_fields: []const CollectedModuleTypeInfo.CollectedRecordFieldInfo,
        arg_type_ids: []const u64,
        ret_type_id: u64,
    };

    const SpeculationEntry = union(enum) {
        var_map: TypeTableKey,
        open_memo: OpenMemoKey,
    };

    /// The table's size when a speculation began; everything past it is the
    /// speculation's own work.
    const SpeculationMark = struct {
        entries_len: usize,
        roots_len: usize,
        log_len: usize,
    };

    const OpenMemoKey = struct {
        ctx: u32,
        artifact_key: CheckedArtifact.CheckedModuleArtifactKey,
        checked_type: CheckedArtifact.CheckedTypeId,
    };

    const ActiveOpen = struct {
        ctx: u32,
        entry_idx: u64,
    };

    /// The identity of a backing opening: the declaration, its application's
    /// args resolved through the bindings active where it is opened, and the
    /// context those args are read in. An arg resolves to a checked type in
    /// some declaration's space, so one that still mentions a bound formal
    /// (`{ a : p0 }` in `N0(p0) := Try({ a : p0 }, Str)`) means a different
    /// type under each instantiation of that declaration; `scope` is then the
    /// context of the opening that bound the formal, which pins its meaning.
    /// Args that mention no bound formal mean the same type wherever they
    /// appear, so their `scope` is 0 and every use site shares the open.
    const OpenCtxEntry = struct {
        decl: NominalDeclIdentity,
        arg_keys: []const TypeTableKey,
        scope: u32,
        ctx: u32,
    };

    fn init(
        gpa: std.mem.Allocator,
        artifacts_by_key: *const ArtifactKeyMap,
    ) TypeTable {
        return .{
            .entries = std.ArrayList(CollectedTypeInfo).empty,
            .var_map = std.AutoHashMap(TypeTableKey, u64).init(gpa),
            .template_bindings = std.AutoHashMap(TypeTableKey, BoundSource).init(gpa),
            .open_memo = std.AutoHashMap(OpenMemoKey, u64).init(gpa),
            .active_opens = .empty,
            .open_ctxs = .empty,
            .gpa = gpa,
            .roots = .empty,
            .box_wrappers = .empty,
            .artifacts_by_key = artifacts_by_key,
        };
    }

    fn deinit(self: *TypeTable) void {
        if (self.unresolved_error) |msg| self.gpa.free(msg);
        for (self.entries.items) |entry| {
            self.freeEntry(entry);
        }
        self.entries.deinit(self.gpa);
        self.speculation_log.deinit(self.gpa);
        self.var_map.deinit();
        self.template_bindings.deinit();
        self.open_memo.deinit();
        self.active_opens.deinit(self.gpa);
        for (self.open_ctxs.items) |entry| self.gpa.free(entry.arg_keys);
        self.open_ctxs.deinit(self.gpa);
        self.roots.deinit(self.gpa);
        self.box_wrappers.deinit(self.gpa);
    }

    /// Find or assign the stable open-context id for opening the backing of
    /// `nominal` (an application of `lookup`'s declaration) under the active
    /// bindings. See `OpenCtxEntry` for what identifies an open.
    fn ctxForOpen(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        nominal: CheckedArtifact.CheckedNominalType,
        lookup: NominalDeclarationLookup,
    ) Allocator.Error!u32 {
        const decl = lookup.identity();
        const arg_keys = try self.gpa.alloc(TypeTableKey, nominal.args.len);
        var owned = false;
        defer if (!owned) self.gpa.free(arg_keys);
        var scope: u32 = 0;
        for (nominal.args, arg_keys) |arg, *arg_key| {
            const resolved = try self.substituteFormal(artifact, arg);
            arg_key.* = .{ .artifact_key = resolved.artifact.key, .checked_type = resolved.checked_type };
            if (scope == 0 and self.template_bindings.count() != 0) {
                if (try self.boundFormalScope(resolved.artifact, resolved.checked_type)) |bound_in| scope = bound_in;
            }
        }
        for (self.open_ctxs.items) |entry| {
            if (entry.scope != scope) continue;
            if (!entry.decl.eql(decl)) continue;
            if (!typeTableKeysEqual(entry.arg_keys, arg_keys)) continue;
            return entry.ctx;
        }
        try self.open_ctxs.ensureUnusedCapacity(self.gpa, 1);
        self.next_open_ctx += 1;
        const ctx = self.next_open_ctx;
        self.open_ctxs.appendAssumeCapacity(.{
            .decl = decl,
            .arg_keys = arg_keys,
            .scope = scope,
            .ctx = ctx,
        });
        owned = true;
        return ctx;
    }

    /// Resolve a checked type through the active formal bindings.
    fn substituteFormal(
        self: *const TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
    ) Allocator.Error!BoundSource {
        // A binding already holds its argument resolved through the bindings
        // in force where the application was opened (`bindNominalFormals`),
        // so one lookup answers it. Following a bound source as a key again
        // would read a formal of an outer opening as one of an inner opening
        // of the same declaration.
        const key = TypeTableKey{ .artifact_key = artifact.key, .checked_type = checked_type };
        if (self.template_bindings.get(key)) |bound| return bound;
        return .{ .artifact = artifact, .checked_type = try artifact.typesView().canonicalId(checked_type) };
    }

    /// Bind `lookup`'s declaration formals to `nominal`'s arguments, resolved
    /// through the enclosing bindings. `bound_in` is the context of the
    /// backing opening that establishes the bindings (0 when the bindings
    /// open no glue entry).
    fn bindNominalFormals(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        nominal: CheckedArtifact.CheckedNominalType,
        lookup: NominalDeclarationLookup,
        bound_in: u32,
        resolved_args: []BoundSource,
        saved: []?BoundSource,
        bound_formals: []bool,
    ) Allocator.Error!void {
        const formals = lookup.declaration.formalArgs(&lookup.artifact.checked_types);
        if (formals.len != nominal.args.len) glueInvariant("nominal application arity disagreed with its declaration in glue nominal opening", .{});

        // Resolve every argument through the enclosing bindings before binding
        // any formal: the substitution is simultaneous, so an argument that
        // mentions a formal this opening rebinds still means the enclosing
        // binding of it.
        for (nominal.args, resolved_args) |arg, *resolved| {
            resolved.* = try self.substituteFormal(artifact, arg);
        }
        for (formals, resolved_args, saved, bound_formals) |formal, resolved, *slot, *is_bound| {
            const fkey = TypeTableKey{ .artifact_key = lookup.artifact.key, .checked_type = formal };
            // A polymorphic application binds a formal to itself; leaving it
            // unbound resolves it as the rigid it is.
            if (checkedArtifactKeysEqual(resolved.artifact.key, fkey.artifact_key) and resolved.checked_type == fkey.checked_type) {
                is_bound.* = false;
                continue;
            }
            is_bound.* = true;
            slot.* = self.template_bindings.get(fkey);
            try self.template_bindings.put(fkey, .{ .artifact = resolved.artifact, .checked_type = resolved.checked_type, .bound_in = bound_in });
        }
    }

    fn restoreNominalFormals(
        self: *TypeTable,
        lookup: NominalDeclarationLookup,
        saved: []const ?BoundSource,
        bound_formals: []const bool,
    ) void {
        const formals = lookup.declaration.formalArgs(&lookup.artifact.checked_types);
        for (formals, saved, bound_formals) |formal, slot, is_bound| {
            if (!is_bound) continue;
            const fkey = TypeTableKey{ .artifact_key = lookup.artifact.key, .checked_type = formal };
            if (slot) |prev| {
                const binding = self.template_bindings.getPtr(fkey) orelse unreachable; // bindNominalFormals put fkey, and nested bindings of it only overwrite it
                binding.* = prev;
            } else {
                _ = self.template_bindings.remove(fkey);
            }
        }
    }

    fn collectHostedFunctionMetadata(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
    ) TypeTableError!HostedFunctionTypeMetadata {
        return self.metadataForFunctionPayload(artifact, CheckedArtifact.checkedFunctionPayload(&artifact.checked_types, checked_type, "hosted declaration"));
    }

    /// The signature of a provided procedure export, whose arguments and
    /// result are roots because the exported symbol takes and returns them.
    fn providedProcedureSignature(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
    ) TypeTableError!CollectedFunctionSignature {
        return self.signatureRoots(artifact, CheckedArtifact.checkedFunctionPayload(&artifact.checked_types, checked_type, "provided procedure export"));
    }

    /// Register a function's result and arguments as roots and return their
    /// entries.
    fn signatureRoots(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        func: CheckedArtifact.CheckedFunctionType,
    ) TypeTableError!CollectedFunctionSignature {
        const ret_id = try self.getOrInsertRoot(artifact, func.ret);
        const arg_ids = try self.gpa.alloc(u64, func.args.len);
        errdefer self.gpa.free(arg_ids);
        for (func.args, 0..) |arg, i| {
            arg_ids[i] = try self.getOrInsertRoot(artifact, arg);
        }
        return .{ .arg_ids = arg_ids, .ret_id = ret_id };
    }

    fn metadataForFunctionPayload(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        func: CheckedArtifact.CheckedFunctionType,
    ) TypeTableError!HostedFunctionTypeMetadata {
        const ret_fields = try self.extractRecordFieldsBound(artifact, func.ret);
        errdefer self.freeRecordFieldInfo(ret_fields);

        var arg_fields: []const CollectedModuleTypeInfo.CollectedRecordFieldInfo = &.{};
        errdefer self.freeRecordFieldInfo(arg_fields);
        if (func.args.len == 1) {
            arg_fields = try self.extractRecordFieldsBound(artifact, func.args[0]);
        }

        const signature = try self.signatureRoots(artifact, func);
        return .{
            .arg_fields = arg_fields,
            .ret_fields = ret_fields,
            .arg_type_ids = signature.arg_ids,
            .ret_type_id = signature.ret_id,
        };
    }

    fn freeRecordFieldInfo(self: *TypeTable, fields: []const CollectedModuleTypeInfo.CollectedRecordFieldInfo) void {
        for (fields) |field| {
            self.gpa.free(field.name);
            self.gpa.free(field.type_str);
        }
        if (fields.len > 0) self.gpa.free(fields);
    }

    fn extractRecordFieldsBound(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
    ) Allocator.Error![]const CollectedModuleTypeInfo.CollectedRecordFieldInfo {
        var fields = std.ArrayList(BoundRecordField).empty;
        defer fields.deinit(self.gpa);
        if (!(try self.collectRecordFieldsForRootBound(artifact, checked_type, &fields))) {
            return &[_]CollectedModuleTypeInfo.CollectedRecordFieldInfo{};
        }

        var indices = try self.gpa.alloc(usize, fields.items.len);
        defer self.gpa.free(indices);
        for (0..fields.items.len) |i| indices[i] = i;

        const SortCtx = struct {
            fields: []const BoundRecordField,

            pub fn lessThan(ctx: @This(), a: usize, b: usize) bool {
                return std.mem.lessThan(
                    u8,
                    ctx.fields[a].artifact.canonical_names.recordFieldLabelText(ctx.fields[a].field.name),
                    ctx.fields[b].artifact.canonical_names.recordFieldLabelText(ctx.fields[b].field.name),
                );
            }
        };
        std.mem.sort(usize, indices, SortCtx{ .fields = fields.items }, SortCtx.lessThan);

        var result_list = std.ArrayList(CollectedModuleTypeInfo.CollectedRecordFieldInfo).empty;
        errdefer {
            for (result_list.items) |item| {
                self.gpa.free(item.name);
                self.gpa.free(item.type_str);
            }
            result_list.deinit(self.gpa);
        }
        for (indices) |idx| {
            const entry = fields.items[idx];
            const field = entry.field;
            const name = try self.gpa.dupe(u8, entry.artifact.canonical_names.recordFieldLabelText(field.name));
            errdefer self.gpa.free(name);
            const type_str = try self.typeStringAllocBound(entry.artifact, field.ty);
            errdefer self.gpa.free(type_str);
            try result_list.append(self.gpa, .{
                .name = name,
                .type_str = type_str,
            });
        }
        return result_list.toOwnedSlice(self.gpa);
    }

    fn collectRecordFieldsForRootBound(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
        fields: *std.ArrayList(BoundRecordField),
    ) Allocator.Error!bool {
        const src = try self.substituteFormal(artifact, checked_type);
        switch (checkedTypePayload(src.artifact, src.checked_type)) {
            .alias => |alias| return try self.collectRecordFieldsForRootBound(src.artifact, alias.backing, fields),
            .nominal => |nominal| {
                const lookup = self.nominalDeclarationFor(src.artifact, nominal) orelse return false;
                const resolved_args = try self.gpa.alloc(BoundSource, nominal.args.len);
                defer self.gpa.free(resolved_args);
                const saved = try self.gpa.alloc(?BoundSource, nominal.args.len);
                defer self.gpa.free(saved);
                const bound_formals = try self.gpa.alloc(bool, nominal.args.len);
                defer self.gpa.free(bound_formals);
                try self.bindNominalFormals(src.artifact, nominal, lookup, 0, resolved_args, saved, bound_formals);
                defer self.restoreNominalFormals(lookup, saved, bound_formals);
                return try self.collectRecordFieldsForRootBound(lookup.artifact, lookup.declaration.backing, fields);
            },
            .record => |record| {
                for (0..record.fields.len()) |field_index| {
                    const field = record.fields.get(field_index);
                    try fields.append(self.gpa, .{ .artifact = src.artifact, .field = field });
                }
                return try self.collectRecordFieldsForRootBound(src.artifact, record.ext, fields);
            },
            .empty_record => return true,
            .pending, .field_kind, .err, .flex, .rigid, .tuple, .function, .tag_union, .empty_tag_union => return false,
        }
    }

    fn typeStringAllocBound(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
    ) Allocator.Error![]const u8 {
        var buf = std.ArrayList(u8).empty;
        errdefer buf.deinit(self.gpa);
        var active = std.AutoHashMap(TypeTableKey, void).init(self.gpa);
        defer active.deinit();
        try self.writeTypeStringBound(artifact, checked_type, &buf, &active);
        return buf.toOwnedSlice(self.gpa);
    }

    fn writeTypeStringBound(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
        buf: *std.ArrayList(u8),
        active: *std.AutoHashMap(TypeTableKey, void),
    ) Allocator.Error!void {
        const src = try self.substituteFormal(artifact, checked_type);
        const key = TypeTableKey{ .artifact_key = src.artifact.key, .checked_type = src.checked_type };
        if (active.contains(key)) {
            try buf.appendSlice(self.gpa, "<cycle>");
            return;
        }
        try active.put(key, {});
        defer _ = active.remove(key);

        switch (checkedTypePayload(src.artifact, src.checked_type)) {
            .pending => glueInvariant("pending checked type reached glue bound type string", .{}),
            .field_kind, .err => glueInvariant("erroneous checked type reached glue bound type string", .{}),
            .flex => try buf.appendSlice(self.gpa, "flex"),
            .rigid => try buf.appendSlice(self.gpa, "rigid"),
            .alias => |alias| try self.writeTypeStringBound(src.artifact, alias.backing, buf, active),
            .record => |record| try self.writeRecordTypeStringBound(src.artifact, record.fields, record.ext, buf, active),
            .tuple => |items| try self.writeTupleTypeStringBound(src.artifact, items, buf, active),
            .nominal => |nominal| try self.writeNominalTypeStringBound(src.artifact, nominal, buf, active),
            .function => |func| try self.writeFunctionTypeStringBound(src.artifact, func, buf, active),
            .empty_record => try buf.appendSlice(self.gpa, "{}"),
            .tag_union => |tag_union| try self.writeTagUnionTypeStringBound(src.artifact, tag_union.tags, tag_union.ext, buf, active),
            .empty_tag_union => try buf.appendSlice(self.gpa, "[]"),
        }
    }

    fn writeNominalTypeStringBound(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        nominal: CheckedArtifact.CheckedNominalType,
        buf: *std.ArrayList(u8),
        active: *std.AutoHashMap(TypeTableKey, void),
    ) Allocator.Error!void {
        const name = TypeTable.getTypeDisplayName(artifact.canonical_names.typeNameText(nominal.name));
        try buf.appendSlice(self.gpa, name);
        const args = artifact.checked_types.nominalDeclaredArgs(nominal);
        if (args.len == 0) return;
        try buf.append(self.gpa, '(');
        for (args, 0..) |arg, i| {
            if (i > 0) try buf.appendSlice(self.gpa, ", ");
            try self.writeTypeStringBound(artifact, arg, buf, active);
        }
        try buf.append(self.gpa, ')');
    }

    fn writeFunctionTypeStringBound(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        func: CheckedArtifact.CheckedFunctionType,
        buf: *std.ArrayList(u8),
        active: *std.AutoHashMap(TypeTableKey, void),
    ) Allocator.Error!void {
        if (func.args.len == 0) {
            try buf.appendSlice(self.gpa, "{}");
        } else {
            for (func.args, 0..) |arg, i| {
                if (i > 0) try buf.appendSlice(self.gpa, ", ");
                try self.writeTypeStringBound(artifact, arg, buf, active);
            }
        }
        try buf.appendSlice(self.gpa, if (func.kind == .effectful) " => " else " -> ");
        try self.writeTypeStringBound(artifact, func.ret, buf, active);
    }

    fn writeRecordTypeStringBound(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        fields: CheckedArtifact.CheckedRecordFields,
        ext: CheckedArtifact.CheckedTypeId,
        buf: *std.ArrayList(u8),
        active: *std.AutoHashMap(TypeTableKey, void),
    ) Allocator.Error!void {
        var all_fields = std.ArrayList(BoundRecordField).empty;
        defer all_fields.deinit(self.gpa);
        var head = fields.iterator();
        while (head.next()) |field| try all_fields.append(self.gpa, .{ .artifact = artifact, .field = field });
        _ = try self.collectRecordFieldsForRootBound(artifact, ext, &all_fields);

        if (all_fields.items.len == 0) {
            try buf.appendSlice(self.gpa, "{}");
            return;
        }

        var indices = try self.gpa.alloc(usize, all_fields.items.len);
        defer self.gpa.free(indices);
        for (0..all_fields.items.len) |i| indices[i] = i;
        const SortCtx = struct {
            fields: []const BoundRecordField,

            pub fn lessThan(ctx: @This(), a: usize, b: usize) bool {
                return std.mem.lessThan(
                    u8,
                    ctx.fields[a].artifact.canonical_names.recordFieldLabelText(ctx.fields[a].field.name),
                    ctx.fields[b].artifact.canonical_names.recordFieldLabelText(ctx.fields[b].field.name),
                );
            }
        };
        std.mem.sort(usize, indices, SortCtx{ .fields = all_fields.items }, SortCtx.lessThan);

        try buf.appendSlice(self.gpa, "{ ");
        for (indices, 0..) |src_idx, i| {
            if (i > 0) try buf.appendSlice(self.gpa, ", ");
            const field = all_fields.items[src_idx];
            try buf.appendSlice(self.gpa, field.artifact.canonical_names.recordFieldLabelText(field.field.name));
            // An optional field renders its kind (`name ?: T`), mirroring the
            // solver-side TypeWriter (design.md "Field Kinds").
            try buf.appendSlice(self.gpa, if (field.field.kind.tag == .optional) " ?: " else " : ");
            try self.writeTypeStringBound(field.artifact, field.field.ty, buf, active);
        }
        try buf.appendSlice(self.gpa, " }");
    }

    fn writeTupleTypeStringBound(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        items: []const CheckedArtifact.CheckedTypeId,
        buf: *std.ArrayList(u8),
        active: *std.AutoHashMap(TypeTableKey, void),
    ) Allocator.Error!void {
        try buf.append(self.gpa, '(');
        for (items, 0..) |item, i| {
            if (i > 0) try buf.appendSlice(self.gpa, ", ");
            try self.writeTypeStringBound(artifact, item, buf, active);
        }
        try buf.append(self.gpa, ')');
    }

    fn writeTagUnionTypeStringBound(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        tags: CheckedArtifact.CheckedTags,
        ext: CheckedArtifact.CheckedTypeId,
        buf: *std.ArrayList(u8),
        active: *std.AutoHashMap(TypeTableKey, void),
    ) Allocator.Error!void {
        var all_tags = std.ArrayList(CheckedArtifact.CheckedTag).empty;
        defer all_tags.deinit(self.gpa);
        try appendTagRowTags(self.gpa, artifact, tags, ext, &all_tags);

        try buf.append(self.gpa, '[');
        for (all_tags.items, 0..) |tag, i| {
            if (i > 0) try buf.appendSlice(self.gpa, ", ");
            try buf.appendSlice(self.gpa, artifact.canonical_names.tagLabelText(tag.name));
            const tag_args = tag.args;
            if (tag_args.len > 0) {
                try buf.append(self.gpa, '(');
                for (tag_args, 0..) |arg, arg_i| {
                    if (arg_i > 0) try buf.appendSlice(self.gpa, ", ");
                    try self.writeTypeStringBound(artifact, arg, buf, active);
                }
                try buf.append(self.gpa, ')');
            }
        }
        try buf.append(self.gpa, ']');
    }

    /// The open-context id of a user-declared nominal application's backing
    /// opening, or null for any other type.
    fn nominalOpenCtx(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
    ) Allocator.Error!?u32 {
        const payload = checkedTypePayload(artifact, checked_type);
        if (payload != .nominal) return null;
        const nominal = payload.nominal;
        if (nominal.builtin != null) return null;
        const lookup = self.nominalDeclarationFor(artifact, nominal) orelse return null;
        return try self.ctxForOpen(artifact, nominal, lookup);
    }

    fn freeEntry(self: *TypeTable, entry: CollectedTypeInfo) void {
        switch (entry.repr) {
            .record => |rec| {
                for (rec.fields) |field| {
                    self.freeDuped(field.name);
                }
                self.gpa.free(rec.fields);
                self.freeDuped(rec.name);
            },
            .tag_union => |tu| {
                for (tu.tags) |tag| {
                    self.freeDuped(tag.name);
                    self.gpa.free(tag.payload_ids);
                }
                self.gpa.free(tu.tags);
                self.freeDuped(tu.name);
            },
            .erased_callable => |callable| {
                if (callable.signature) |signature| self.gpa.free(signature.arg_ids);
            },
            .unknown => |unknown| {
                self.freeDuped(unknown.name);
            },
            .box,
            .list,
            .bool_,
            .dec,
            .f32_,
            .f64_,
            .i8_,
            .i16_,
            .i32_,
            .i64_,
            .i128_,
            .u8_,
            .u16_,
            .u32_,
            .u64_,
            .u128_,
            .u8x16,
            .i8x16,
            .u16x8,
            .i16x8,
            .u32x4,
            .i32x4,
            .u64x2,
            .i64x2,
            .str_,
            .unit,
            => {},
        }
        if (entry.abi) |abi| {
            switch (abi.details) {
                .record => |fields| {
                    self.freeAbiFieldLayouts(fields);
                },
                .tag_union => |tu| {
                    for (tu.tags) |tag| {
                        self.freeDuped(tag.name);
                        self.gpa.free(tag.payload_ids);
                        self.freeAbiFieldLayouts(tag.payload_fields);
                    }
                    if (tu.tags.len > 0) self.gpa.free(tu.tags);
                },
                .builtin => {},
            }
        }
    }

    /// Free a slice that was created with gpa.dupe. Skips empty slices, which
    /// may point into static memory (e.g. the `.unknown = ""` placeholder).
    fn freeDuped(self: *TypeTable, slice: []const u8) void {
        if (slice.len == 0) return;
        self.gpa.free(slice);
    }

    fn freeAbiFieldLayouts(self: *TypeTable, fields: []const CollectedAbiFieldLayout) void {
        for (fields) |field| self.freeDuped(field.name);
        if (fields.len > 0) self.gpa.free(fields);
    }

    fn freeCollectedRecordFieldNames(self: *TypeTable, fields: []const CollectedRecordField) void {
        for (fields) |field| self.freeDuped(field.name);
    }

    fn freeCollectedRecordFields(self: *TypeTable, fields: []const CollectedRecordField, populated: usize) void {
        self.freeCollectedRecordFieldNames(fields[0..populated]);
        self.gpa.free(fields);
    }

    /// Clear the checked-type map when switching modules (checked ids are artifact-local).
    fn clearVarMap(self: *TypeTable) void {
        self.var_map.clearRetainingCapacity();
    }

    /// Record the user-facing glue error for a glue-visible type that holds an
    /// unresolved (flex/rigid) type variable by value, naming the type and its
    /// declaring module. Keeps the first message; the whole glue run aborts on
    /// the first such type, so later ones are never inspected.
    fn recordUnresolvedByValue(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
    ) Allocator.Error!void {
        if (self.unresolved_error != null) return;
        const type_name = try self.typeStringAllocBound(artifact, checked_type);
        defer self.gpa.free(type_name);
        const module_name = artifact.moduleEnvConst().module_name;
        const value_name = self.boundary_value_name orelse "";
        self.unresolved_error = try std.fmt.allocPrint(
            self.gpa,
            "The type `{s}` from module `{s}`{s}{s}{s} still has an unresolved type variable, so it has no committed memory layout and glue cannot generate bindings for it. The host holds this value directly, so its size must be known. Put the type variable, or any value that contains it, in a `Box`: the host then holds only an opaque pointer.",
            .{
                type_name,
                module_name,
                if (value_name.len == 0) "" else " (in the signature of `",
                value_name,
                if (value_name.len == 0) "" else "`)",
            },
        );
    }

    /// Convert a checked type the host sees directly and register it as a root
    /// layout request, so `attachAbiLayouts` asks the compiler for its
    /// committed layout by checked type id.
    fn getOrInsertRoot(
        self: *TypeTable,
        artifact_in: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type_in: CheckedArtifact.CheckedTypeId,
    ) TypeTableError!u64 {
        const src = try self.substituteFormal(artifact_in, checked_type_in);
        // A root is requested from the compiler by checked type id, which
        // names a declaration-space type when this root sits inside a nominal
        // backing opening. Formal substitution only rewrites a type that IS a
        // bound formal, so a type that merely mentions one has no checked id
        // for its instantiation and the compiler would lay out the template
        // with the formal sealed to zero size. Such a root is only ever a
        // stored callable's argument or result, and `convertFunc` answers the
        // error by leaving the callable's signature opaque.
        if (self.template_bindings.count() != 0 and try self.boundFormalScope(src.artifact, src.checked_type) != null) {
            return error.UnresolvedByValue;
        }
        const idx = self.getOrInsert(src.artifact, src.checked_type, .by_value) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.UnresolvedByValue => {
                // A bare unresolved root has no enclosing composite to name
                // the error. Keep a more specific inner diagnostic if present.
                try self.recordUnresolvedByValue(src.artifact, src.checked_type);
                return error.UnresolvedByValue;
            },
        };
        const slot = try self.roots.getOrPut(self.gpa, idx);
        if (!slot.found_existing) {
            slot.value_ptr.* = .{ .artifact = src.artifact, .checked_type = src.checked_type };
        }
        return idx;
    }

    /// When a checked type contains, anywhere inside it, a type variable that
    /// an active nominal backing opening binds to an argument, the context of
    /// the opening that bound the first one found; null when it contains none.
    /// A type lies in one declaration's space, so every formal it mentions was
    /// bound by the same opening. The type itself is checked after formal
    /// substitution, so only nested mentions matter.
    fn boundFormalScope(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
    ) Allocator.Error!?u32 {
        var visited = std.AutoHashMap(TypeTableKey, void).init(self.gpa);
        defer visited.deinit();
        return self.boundFormalScopeInner(artifact, checked_type, &visited);
    }

    fn boundFormalScopeInner(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
        visited: *std.AutoHashMap(TypeTableKey, void),
    ) Allocator.Error!?u32 {
        const key = TypeTableKey{ .artifact_key = artifact.key, .checked_type = checked_type };
        if (visited.contains(key)) return null;
        try visited.put(key, {});
        switch (checkedTypePayload(artifact, checked_type)) {
            .pending, .field_kind, .err, .empty_record, .empty_tag_union => return null,
            .flex, .rigid => return if (self.template_bindings.get(key)) |binding| binding.bound_in else null,
            .alias => |alias| return self.boundFormalScopeInner(artifact, alias.backing, visited),
            .record => |record| {
                for (0..record.fields.len()) |field_index| {
                    const field = record.fields.get(field_index);
                    if (try self.boundFormalScopeInner(artifact, field.ty, visited)) |scope| return scope;
                }
                return self.boundFormalScopeInner(artifact, record.ext, visited);
            },
            .tuple => |items| {
                for (items) |item| {
                    if (try self.boundFormalScopeInner(artifact, item, visited)) |scope| return scope;
                }
                return null;
            },
            .nominal => |nominal| {
                for (nominal.args) |arg| {
                    if (try self.boundFormalScopeInner(artifact, arg, visited)) |scope| return scope;
                }
                return null;
            },
            .function => |func| {
                for (func.args) |arg| {
                    if (try self.boundFormalScopeInner(artifact, arg, visited)) |scope| return scope;
                }
                return self.boundFormalScopeInner(artifact, func.ret, visited);
            },
            .tag_union => |tag_union| {
                for (0..tag_union.tags.len()) |tag_index| {
                    const tag = tag_union.tags.get(tag_index);
                    for (tag.args) |arg| {
                        if (try self.boundFormalScopeInner(artifact, arg, visited)) |scope| return scope;
                    }
                }
                return self.boundFormalScopeInner(artifact, tag_union.ext, visited);
            },
        }
    }

    /// Reuse a completed conversion, not its previous use's permission to be
    /// opaque. Nominal wrappers can memoize an unknown backing just like bare
    /// variables. Recursive opens are handled before either memo lookup.
    fn reuseEntry(self: *const TypeTable, idx: u64, position: ValuePosition) error{UnresolvedByValue}!u64 {
        if (position == .by_value and self.entries.items[@intCast(idx)].repr == .unknown) {
            return error.UnresolvedByValue;
        }
        return idx;
    }

    /// Get an existing type table index for a checked type, or insert a new entry.
    /// Pre-registers a placeholder before conversion to prevent infinite recursion
    /// on cyclic types (the placeholder is updated in-place after conversion).
    fn getOrInsert(
        self: *TypeTable,
        artifact_in: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type_in: CheckedArtifact.CheckedTypeId,
        position: ValuePosition,
    ) TypeTableError!u64 {
        const src = try self.substituteFormal(artifact_in, checked_type_in);
        const artifact = src.artifact;
        const checked_type = src.checked_type;

        // A type variable held by value has no committed layout of its own.
        // This runs before the memo lookup: the same variable may already have
        // an entry from a heap-indirect position, where it is legitimately an
        // opaque pointer target.
        if (position == .by_value and unresolvedVariableWithoutDefault(artifact, checked_type)) {
            return error.UnresolvedByValue;
        }

        // A recursive backing reference to a nominal currently being opened
        // (same open identity) resolves to that open's in-progress entry.
        const nominal_ctx = try self.nominalOpenCtx(artifact, checked_type);
        if (nominal_ctx) |ctx| {
            for (self.active_opens.items) |open| {
                if (open.ctx == ctx) return open.entry_idx;
            }
        }

        // While opening a backing, non-nominal declaration-space entries memoize
        // in the per-open table (keyed by open ctx) rather than the global
        // `var_map`, so the same structure opened at different arguments does
        // not alias.
        const idx: u64 = idx: {
            if (self.open_ctx != 0) {
                const mkey = OpenMemoKey{ .ctx = self.open_ctx, .artifact_key = artifact.key, .checked_type = checked_type };
                if (self.open_memo.get(mkey)) |existing| return self.reuseEntry(existing, position);
                const reserved: u64 = @intCast(self.entries.items.len);
                try self.entries.append(self.gpa, .{
                    .repr = .{ .unknown = .{ .name = "" } },
                });
                try self.open_memo.put(mkey, reserved);
                if (self.speculation_depth != 0) try self.speculation_log.append(self.gpa, .{ .open_memo = mkey });
                break :idx reserved;
            }
            const key = TypeTableKey{ .artifact_key = artifact.key, .checked_type = checked_type };
            if (self.var_map.get(key)) |existing| return self.reuseEntry(existing, position);
            const reserved: u64 = @intCast(self.entries.items.len);
            try self.entries.append(self.gpa, .{
                .repr = .{ .unknown = .{ .name = "" } },
            });
            try self.var_map.put(key, reserved);
            if (self.speculation_depth != 0) try self.speculation_log.append(self.gpa, .{ .var_map = key });
            break :idx reserved;
        };

        const repr: CollectedTypeRepr = switch (position) {
            .by_value => self.convertCheckedType(artifact, checked_type, idx) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.UnresolvedByValue => {
                    // The innermost composite holding the variable by value is the
                    // type the user can act on; outer types keep its message.
                    try self.recordUnresolvedByValue(artifact, checked_type);
                    return error.UnresolvedByValue;
                },
            },
            .heap_indirect => repr: {
                // Whether the target has a committed layout is decided by
                // attempting its conversion. On failure everything the attempt
                // registered is undone, so no partial description of the
                // target survives, and the entry reserved above becomes the
                // opaque pointer target.
                const mark = self.beginSpeculation();
                defer self.endSpeculation();
                break :repr self.convertCheckedType(artifact, checked_type, idx) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.UnresolvedByValue => {
                        self.rollbackSpeculation(mark);
                        break :repr .{ .unknown = .{ .name = try self.typeStringAllocBound(artifact, checked_type) } };
                    },
                };
            },
        };

        self.entries.items[@intCast(idx)].repr = repr;

        return idx;
    }

    /// Name an anonymous struct by a STRUCTURAL content hash (field names in
    /// committed memory order + each field's structural identity), not the
    /// volatile type-table index. This keeps host-facing names stable across
    /// any change that reorders the type table (issue #9983's backing opening
    /// inserts entries), and deduplicates structurally identical anonymous
    /// structs. Runs once the record's fields are in committed order and its
    /// children carry their final names.
    fn nameAnonymousRecord(self: *TypeTable, entry_idx: u64) Allocator.Error!void {
        const rec = self.entries.items[@intCast(entry_idx)].repr.record;
        if (!rec.anonymous or rec.name.len != 0) return;
        var hasher = std.hash.Wyhash.init(0);
        for (rec.fields) |field| {
            hasher.update(field.name);
            hasher.update(&[_]u8{0});
            self.hashStructuralId(&hasher, field.type_id);
            hasher.update(&[_]u8{0});
        }
        self.entries.items[@intCast(entry_idx)].repr.record.name = try std.fmt.allocPrint(self.gpa, "__AnonStruct_{x}", .{hasher.final()});
    }

    /// Mix a checked type's STABLE structural identity into `hasher` for naming
    /// anonymous structs independently of type-table entry order. Named types
    /// (record/tag/unknown) contribute their name; list/box recurse into their
    /// element; everything else contributes its variant tag. Recursion
    /// terminates at named types (a recursive structure routes through a named
    /// nominal), so this never loops.
    fn hashStructuralId(self: *const TypeTable, hasher: *std.hash.Wyhash, type_id: u64) void {
        if (type_id >= self.entries.items.len) {
            hasher.update("?");
            return;
        }
        const repr = self.entries.items[@intCast(type_id)].repr;
        if (repr == .record) {
            hasher.update(repr.record.name);
        } else if (repr == .tag_union) {
            hasher.update(repr.tag_union.name);
        } else if (repr == .unknown) {
            hasher.update(repr.unknown.name);
        } else if (repr == .list) {
            const l = repr.list;
            hasher.update("list:");
            self.hashStructuralId(hasher, l.elem_id);
        } else if (repr == .box) {
            const b = repr.box;
            hasher.update("box:");
            self.hashStructuralId(hasher, b.inner_id);
        } else {
            hasher.update(@tagName(repr));
        }
    }

    /// The by-value representation checking assigned to an unresolved type
    /// variable through its literal or row default, or null when it has none.
    /// Checking finalizes these defaults before publication and Monotype
    /// lowering seals them the same way (`lowerCheckedTypeVariable` in
    /// `src/postcheck/monotype/lower.zig`), so this mirrors that switch and
    /// the repr matches the committed layout.
    fn defaultedVariableRepr(variable: CheckedArtifact.CheckedTypeVariable) ?CollectedTypeRepr {
        if (variable.numeric_default_phase) |phase| {
            const target = CheckedArtifact.literal_defaulting.defaultTargetForPhase(phase) orelse
                glueInvariant("checking-finalized numeric variable reached glue unresolved", .{});
            return switch (target) {
                .dec => .dec,
                .str => .str_,
            };
        }
        if (variable.row_default) |row_default| {
            return switch (row_default) {
                .empty_record, .empty_tag_union => .unit,
            };
        }
        return null;
    }

    /// True when a checked type (through aliases) is a type variable that
    /// checking left without any default, i.e. one with no by-value
    /// representation.
    fn unresolvedVariableWithoutDefault(
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
    ) bool {
        var current = checked_type;
        while (true) {
            switch (checkedTypePayload(artifact, current)) {
                .alias => |alias| current = alias.backing,
                .flex, .rigid => |variable| return defaultedVariableRepr(variable) == null,
                .pending, .field_kind, .err, .record, .tuple, .nominal, .function, .empty_record, .tag_union, .empty_tag_union => return false,
            }
        }
    }

    /// One compiler lowering of an artifact that owns roots. Every lowering
    /// stays alive until all roots are attached, so a root's own committed
    /// layout is known before any edge walk reaches its entry.
    const ArtifactLowering = struct {
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        abi_layouts: lir.CheckedPipeline.CheckedAbiLayouts,
        /// Committed layout per requested root checked type.
        root_layouts: collections.DenseMapUnmanaged(CheckedArtifact.CheckedTypeId, layout.Idx),

        fn deinit(self: *ArtifactLowering, gpa: Allocator) void {
            self.root_layouts.deinit(gpa);
            self.abi_layouts.deinit();
        }
    };

    /// Attach committed ABI facts to every entry.
    ///
    /// Each root's checked type is requested from one compiler lowering of the
    /// artifact that owns it, and that lowering's layout store is the only
    /// authority for every layout fact glue emits. From each root the walk
    /// descends the entry graph in lockstep with the committed layout: struct
    /// fields by original index, tag payloads by discriminant, list elements
    /// and box payloads by child layout. A slot the compiler boxed while the
    /// child's own layout stays by value (recursive-slot storage inside a
    /// recursive type group) is repointed to a box wrapper entry, so a type's
    /// shape never depends on which parent reached it first.
    fn attachAbiLayouts(self: *TypeTable, build_env: *BuildEnv) (Allocator.Error || lir.CheckedPipeline.HostedBindingError)!void {
        var lowerings = std.ArrayList(ArtifactLowering).empty;
        defer {
            for (lowerings.items) |*lowering| lowering.deinit(self.gpa);
            lowerings.deinit(self.gpa);
        }

        for (self.roots.values()) |root| {
            if (findLowering(lowerings.items, root.artifact) != null) continue;
            try self.lowerArtifactRoots(build_env, root.artifact, &lowerings);
        }

        for (self.roots.keys(), self.roots.values()) |entry_idx, root| {
            const lowering = findLowering(lowerings.items, root.artifact) orelse unreachable; // the loop above lowered every root's artifact
            const layout_idx = lowering.root_layouts.get(root.checked_type) orelse
                glueInvariant("compiler emitted no layout for requested glue root checked type {d}", .{@backingInt(root.checked_type)});
            try self.attachEntryLayout(lowering.abi_layouts.layouts(), entry_idx, layout_idx);
        }

        for (self.entries.items, 0..) |entry, idx| {
            if (entry.abi == null) {
                glueInvariant("missing compiler-emitted ABI layout for glue type id {d}", .{idx});
            }
        }

        try self.assignHostRcPlans();
        try self.assignShapeIds();
    }

    /// Decide each entry's `HostRcPlan`.
    ///
    /// An entry holds an opaque heap target when it is a box or list over an
    /// `unknown` entry, or when anything it owns does. Ownership follows box
    /// payloads, list items, record fields and tag payloads; an erased
    /// callable releases its own captures, so its signature is not followed.
    /// The committed layout cannot answer this: it was selected with the
    /// application's type variables sealed, so it reports `Box(model)` as a
    /// box over nothing and `Box({ model : model, n : U64 })` as a box over a
    /// struct. Both are one Roc reference the host owns and cannot release.
    fn assignHostRcPlans(self: *TypeTable) Allocator.Error!void {
        const holds_opaque = try self.gpa.alloc(bool, self.entries.items.len);
        defer self.gpa.free(holds_opaque);
        @memset(holds_opaque, false);

        // Least fixed point: a recursive type holds an opaque target only if
        // some entry in its group reaches one.
        var changed = true;
        while (changed) {
            changed = false;
            for (self.entries.items, holds_opaque) |entry, *holds| {
                if (holds.*) continue;
                if (!self.ownsOpaqueTarget(entry.repr, holds_opaque)) continue;
                holds.* = true;
                changed = true;
            }
        }

        for (self.entries.items, holds_opaque) |*entry, holds| {
            const abi = &entry.abi.?;
            if (holds) {
                abi.contains_refcounted = true;
                entry.rc = .roc_released;
            } else {
                entry.rc = if (abi.contains_refcounted) .refcounted else .noop;
            }
        }
    }

    fn ownsOpaqueTarget(self: *const TypeTable, repr: CollectedTypeRepr, holds_opaque: []const bool) bool {
        switch (repr) {
            .box => |box| return self.isOpaqueOrHolds(box.inner_id, holds_opaque),
            .list => |list_repr| return self.isOpaqueOrHolds(list_repr.elem_id, holds_opaque),
            .record => |rec| {
                for (rec.fields) |field| {
                    if (!field.is_padding and holds_opaque[@intCast(field.type_id)]) return true;
                }
                return false;
            },
            .tag_union => |tu| {
                for (tu.tags) |tag| {
                    for (tag.payload_ids) |payload_id| {
                        if (holds_opaque[@intCast(payload_id)]) return true;
                    }
                }
                return false;
            },
            .erased_callable, .unknown, .unit, .bool_, .dec, .f32_, .f64_, .i8_, .i16_, .i32_, .i64_, .i128_, .u8_, .u16_, .u32_, .u64_, .u128_, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .str_ => return false,
        }
    }

    fn isOpaqueOrHolds(self: *const TypeTable, target: u64, holds_opaque: []const bool) bool {
        return self.entries.items[@intCast(target)].repr == .unknown or holds_opaque[@intCast(target)];
    }

    /// Assign every entry its `shape_id` by partition refinement.
    ///
    /// Entries start grouped by everything a generator reads from one entry
    /// alone (repr variant, names, layout facts, ownership plan). Each round
    /// splits a group whose members' children fall in different groups, and
    /// the partition is final once a round splits nothing. Two entries end in
    /// the same group exactly when no path through their children ever tells
    /// them apart, which is the equality recursive types need: comparing the
    /// two graphs field by field would never terminate on them.
    fn assignShapeIds(self: *TypeTable) Allocator.Error!void {
        const count = self.entries.items.len;
        if (count == 0) return;

        var arena_state = std.heap.ArenaAllocator.init(self.gpa);
        defer arena_state.deinit();
        const arena = arena_state.allocator();

        var classes = try arena.alloc(u32, count);
        var next_classes = try arena.alloc(u32, count);
        var first_entries = std.ArrayList(u64).empty;
        var key = std.ArrayList(u8).empty;

        var class_count: usize = 0;
        {
            var interned = std.StringHashMap(u32).init(arena);
            for (self.entries.items, 0..) |entry, idx| {
                key.clearRetainingCapacity();
                try appendEntryShapeKey(arena, &key, entry);
                const slot = try interned.getOrPut(key.items);
                if (!slot.found_existing) {
                    slot.key_ptr.* = try arena.dupe(u8, key.items);
                    slot.value_ptr.* = @intCast(interned.count() - 1);
                }
                classes[idx] = slot.value_ptr.*;
            }
            class_count = interned.count();
        }

        while (true) {
            var interned = std.StringHashMap(u32).init(arena);
            first_entries.clearRetainingCapacity();
            for (self.entries.items, 0..) |entry, idx| {
                key.clearRetainingCapacity();
                try appendShapeInt(arena, &key, classes[idx]);
                try appendChildClasses(arena, &key, entry.repr, classes);
                const slot = try interned.getOrPut(key.items);
                if (!slot.found_existing) {
                    slot.key_ptr.* = try arena.dupe(u8, key.items);
                    slot.value_ptr.* = @intCast(interned.count() - 1);
                    try first_entries.append(arena, idx);
                }
                next_classes[idx] = slot.value_ptr.*;
            }
            const refined_count = interned.count();
            std.mem.swap([]u32, &classes, &next_classes);
            // A round only ever splits groups, so an unchanged count means an
            // unchanged partition.
            if (refined_count == class_count) break;
            class_count = refined_count;
        }

        for (self.entries.items, classes) |*entry, class| {
            entry.shape_id = first_entries.items[class];
        }
    }

    fn appendShapeInt(gpa: Allocator, key: *std.ArrayList(u8), value: u64) Allocator.Error!void {
        try key.appendSlice(gpa, std.mem.asBytes(&value));
    }

    fn appendShapeText(gpa: Allocator, key: *std.ArrayList(u8), text: []const u8) Allocator.Error!void {
        try appendShapeInt(gpa, key, text.len);
        try key.appendSlice(gpa, text);
    }

    fn appendShapeFields(gpa: Allocator, key: *std.ArrayList(u8), fields: []const CollectedAbiFieldLayout) Allocator.Error!void {
        try appendShapeInt(gpa, key, fields.len);
        for (fields) |field| {
            try appendShapeText(gpa, key, field.name);
            for ([_]u64{ field.original_index, @intFromBool(field.is_padding), field.offset32, field.offset64, field.size32, field.alignment32, field.size64, field.alignment64 }) |fact| {
                try appendShapeInt(gpa, key, fact);
            }
        }
    }

    /// Everything a generator reads from `entry` itself, with every reference
    /// to another entry left out; `appendChildClasses` covers those.
    fn appendEntryShapeKey(gpa: Allocator, key: *std.ArrayList(u8), entry: CollectedTypeInfo) Allocator.Error!void {
        try appendShapeInt(gpa, key, @backingInt(std.meta.activeTag(entry.repr)));
        try appendShapeInt(gpa, key, @backingInt(entry.rc));
        switch (entry.repr) {
            .record => |rec| {
                try appendShapeText(gpa, key, rec.name);
                try appendShapeInt(gpa, key, @intFromBool(rec.anonymous));
                try appendShapeInt(gpa, key, rec.fields.len);
                for (rec.fields) |field| {
                    try appendShapeText(gpa, key, field.name);
                    try appendShapeInt(gpa, key, @intFromBool(field.is_padding));
                }
            },
            .tag_union => |tu| {
                try appendShapeText(gpa, key, tu.name);
                try appendShapeInt(gpa, key, tu.tags.len);
                for (tu.tags) |tag| {
                    try appendShapeText(gpa, key, tag.name);
                    try appendShapeInt(gpa, key, tag.payload_ids.len);
                }
            },
            .unknown => |unknown| try appendShapeText(gpa, key, unknown.name),
            .erased_callable => |callable| {
                const arity: u64 = if (callable.signature) |signature| signature.arg_ids.len + 1 else 0;
                try appendShapeInt(gpa, key, arity);
            },
            .box, .list, .unit, .bool_, .dec, .f32_, .f64_, .i8_, .i16_, .i32_, .i64_, .i128_, .u8_, .u16_, .u32_, .u64_, .u128_, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .str_ => {},
        }

        const abi = entry.abi.?;
        for ([_]u64{ abi.size_align.size32, abi.size_align.alignment32, abi.size_align.size64, abi.size_align.alignment64, @intFromBool(abi.contains_refcounted) }) |fact| {
            try appendShapeInt(gpa, key, fact);
        }
        switch (abi.details) {
            .builtin => {},
            .record => |fields| try appendShapeFields(gpa, key, fields),
            .tag_union => |tu| {
                for ([_]u64{ tu.discriminant_size, tu.discriminant_offset32, tu.discriminant_offset64, @intFromBool(tu.has_payload), tu.tags.len }) |fact| {
                    try appendShapeInt(gpa, key, fact);
                }
                for (tu.tags) |tag| {
                    try appendShapeText(gpa, key, tag.name);
                    for ([_]u64{ tag.discriminant, tag.payload_size32, tag.payload_alignment32, tag.payload_size64, tag.payload_alignment64 }) |fact| {
                        try appendShapeInt(gpa, key, fact);
                    }
                    try appendShapeFields(gpa, key, tag.payload_fields);
                }
            },
        }
    }

    /// The current classes of the entries `repr` refers to, in repr order.
    fn appendChildClasses(gpa: Allocator, key: *std.ArrayList(u8), repr: CollectedTypeRepr, classes: []const u32) Allocator.Error!void {
        switch (repr) {
            .box => |box| try appendShapeInt(gpa, key, classes[@intCast(box.inner_id)]),
            .list => |list_repr| try appendShapeInt(gpa, key, classes[@intCast(list_repr.elem_id)]),
            .record => |rec| {
                for (rec.fields) |field| {
                    if (!field.is_padding) try appendShapeInt(gpa, key, classes[@intCast(field.type_id)]);
                }
            },
            .tag_union => |tu| {
                for (tu.tags) |tag| {
                    for (tag.payload_ids) |payload_id| try appendShapeInt(gpa, key, classes[@intCast(payload_id)]);
                }
            },
            .erased_callable => |callable| {
                if (callable.signature) |signature| {
                    for (signature.arg_ids) |arg_id| try appendShapeInt(gpa, key, classes[@intCast(arg_id)]);
                    try appendShapeInt(gpa, key, classes[@intCast(signature.ret_id)]);
                }
            },
            .unknown, .unit, .bool_, .dec, .f32_, .f64_, .i8_, .i16_, .i32_, .i64_, .i128_, .u8_, .u16_, .u32_, .u64_, .u128_, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .str_ => {},
        }
    }

    fn findLowering(lowerings: []ArtifactLowering, artifact: *const CheckedArtifact.CheckedModuleArtifact) ?*ArtifactLowering {
        for (lowerings) |*lowering| {
            if (lowering.artifact == artifact) return lowering;
        }
        return null;
    }

    fn lowerArtifactRoots(
        self: *TypeTable,
        build_env: *BuildEnv,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        lowerings: *std.ArrayList(ArtifactLowering),
    ) (Allocator.Error || lir.CheckedPipeline.HostedBindingError)!void {
        var requests = std.ArrayList(CheckedArtifact.CheckedTypeId).empty;
        defer requests.deinit(self.gpa);
        var root_layouts: collections.DenseMapUnmanaged(CheckedArtifact.CheckedTypeId, layout.Idx) = .empty;
        errdefer root_layouts.deinit(self.gpa);
        for (self.roots.values()) |root| {
            if (root.artifact != artifact) continue;
            const slot = try root_layouts.getOrPut(self.gpa, root.checked_type);
            if (slot.found_existing) continue;
            slot.value_ptr.* = .zst;
            try requests.append(self.gpa, root.checked_type);
        }

        const imported_artifacts = try build_env.collectImportedArtifactViews(self.gpa, artifact);
        defer self.gpa.free(imported_artifacts);
        const relation_artifacts = try build_env.collectRelationArtifactViews(self.gpa, artifact);
        defer self.gpa.free(relation_artifacts);

        var abi_layouts = try lir.CheckedPipeline.resolveCheckedAbiLayouts(
            self.gpa,
            .{
                .root = CheckedArtifact.loweringViewWithRelations(artifact, relation_artifacts),
                .imports = imported_artifacts,
            },
            requests.items,
            .u64,
        );
        errdefer abi_layouts.deinit();
        for (requests.items, abi_layouts.roots) |request, layout_idx| {
            root_layouts.getPtr(request).?.* = layout_idx;
        }

        try lowerings.append(self.gpa, .{
            .artifact = artifact,
            .abi_layouts = abi_layouts,
            .root_layouts = root_layouts,
        });
    }

    fn layoutIsBox(layout_val: layout.Layout) bool {
        return layout_val.tag == .box or layout_val.tag == .box_of_zst;
    }

    /// The entry a parent slot references for a committed child layout. When
    /// the compiler boxed the slot but the child's repr is a by-value type,
    /// the slot gets the child's box wrapper entry and that wrapper is what is
    /// attached with the box layout; the child itself is attached with the
    /// payload layout through the wrapper. An opaque pointer target is never
    /// wrapped: the layout committed for its type describes nothing the host
    /// can rely on, boxed or not.
    fn childSlotFor(
        self: *TypeTable,
        store: *const layout.Store,
        child: u64,
        layout_idx: layout.Idx,
    ) Allocator.Error!ChildSlot {
        const child_repr = self.entries.items[@intCast(child)].repr;
        if (layoutIsBox(store.getLayout(layout_idx)) and child_repr != .box and child_repr != .unknown) {
            const slot = try self.box_wrappers.getOrPut(self.gpa, child);
            if (!slot.found_existing) {
                const wrapper: u64 = @intCast(self.entries.items.len);
                try self.entries.append(self.gpa, .{ .repr = .{ .box = .{ .inner_id = child } } });
                slot.value_ptr.* = wrapper;
            }
            return .{ .entry = slot.value_ptr.*, .layout_idx = layout_idx };
        }
        return .{ .entry = child, .layout_idx = layout_idx };
    }

    /// Attach the committed layout `layout_idx` to entry `entry_idx`, then
    /// descend into its children with their committed child layouts. Child
    /// slots are resolved (and boxed slots wrapped) before this entry's ABI is
    /// set, and the ABI is set before descending, so a recursive type group
    /// terminates at the entry already carrying its facts. An entry reached
    /// again through another parent must agree with the facts it carries.
    fn attachEntryLayout(
        self: *TypeTable,
        store: *const layout.Store,
        entry_idx: u64,
        layout_idx: layout.Idx,
    ) Allocator.Error!void {
        if (self.entries.items[@intCast(entry_idx)].repr == .unknown) {
            // An opaque pointer target has no host-knowable layout. Whatever
            // the compiler committed for its type stands in for variables the
            // application has yet to choose, so none of it is a fact about the
            // value the host will hold a pointer to, and the entry carries no
            // size of its own.
            if (self.entries.items[@intCast(entry_idx)].abi == null) {
                self.entries.items[@intCast(entry_idx)].abi = try self.abiForLayout(store, .zst, self.entries.items[@intCast(entry_idx)].repr);
            }
            return;
        }
        const layout_val = store.getLayout(layout_idx);
        if (self.entries.items[@intCast(entry_idx)].abi) |abi| {
            const size_align = abiSizeAlign(store, layout_val);
            if (!std.meta.eql(size_align, abi.size_align)) {
                glueInvariant("glue type id {d} reached ABI attachment with two different committed layouts", .{entry_idx});
            }
            return;
        }
        switch (self.entries.items[@intCast(entry_idx)].repr) {
            .record => |rec| {
                if (layout_val.tag == .zst) {
                    // Every field is zero-sized; the reflected field order is
                    // the only order there is.
                    self.entries.items[@intCast(entry_idx)].abi = try self.abiForLayout(store, layout_idx, self.entries.items[@intCast(entry_idx)].repr);
                    for (rec.fields) |field| try self.attachEntryLayout(store, field.type_id, .zst);
                    try self.nameAnonymousRecord(entry_idx);
                    return;
                }
                if (layout_val.tag != .struct_) {
                    glueInvariant("record glue type reached ABI attachment with {s} layout", .{@tagName(layout_val.tag)});
                }
                var slots = std.ArrayList(ChildSlot).empty;
                defer slots.deinit(self.gpa);
                const committed_fields = try self.recordFieldsInCommittedOrder(store, layout_val, rec.fields, &slots);
                self.freeCollectedRecordFields(rec.fields, rec.fields.len);
                self.entries.items[@intCast(entry_idx)].repr.record.fields = committed_fields;
                self.entries.items[@intCast(entry_idx)].abi = try self.abiForLayout(store, layout_idx, self.entries.items[@intCast(entry_idx)].repr);
                for (slots.items) |slot| try self.attachEntryLayout(store, slot.entry, slot.layout_idx);
                try self.nameAnonymousRecord(entry_idx);
            },
            .tag_union => |tu| {
                if (layout_val.tag == .zst) {
                    self.entries.items[@intCast(entry_idx)].abi = try self.abiForLayout(store, layout_idx, self.entries.items[@intCast(entry_idx)].repr);
                    for (tu.tags) |tag| {
                        for (tag.payload_ids) |payload_id| try self.attachEntryLayout(store, payload_id, .zst);
                    }
                    return;
                }
                if (layout_val.tag != .tag_union) {
                    glueInvariant("tag-union glue type reached ABI attachment with {s} layout", .{@tagName(layout_val.tag)});
                }
                const info = store.getTagUnionInfo(layout_val);
                if (info.variants.len != tu.tags.len) {
                    glueInvariant("tag-union ABI variant count {d} differed from reflected tag count {d}", .{ info.variants.len, tu.tags.len });
                }
                var slots = std.ArrayList(ChildSlot).empty;
                defer slots.deinit(self.gpa);
                for (tu.tags, 0..) |tag, tag_index| {
                    const payload_layout_idx = info.variants.get(@intCast(tag_index)).payload_layout;
                    switch (tag.payload_ids.len) {
                        0 => {},
                        // A single payload is stored directly, not as a
                        // one-field tuple.
                        1 => {
                            const slot = try self.childSlotFor(store, tag.payload_ids[0], payload_layout_idx);
                            tag.payload_ids[0] = slot.entry;
                            try slots.append(self.gpa, slot);
                        },
                        else => {
                            const payload_layout = store.getLayout(payload_layout_idx);
                            if (payload_layout.tag == .zst) {
                                for (tag.payload_ids) |payload_id| try slots.append(self.gpa, .{ .entry = payload_id, .layout_idx = .zst });
                                continue;
                            }
                            if (payload_layout.tag != .struct_) {
                                glueInvariant("multi-payload tag variant reached ABI attachment with {s} payload layout", .{@tagName(payload_layout.tag)});
                            }
                            const payload_info = store.getStructInfo(payload_layout);
                            for (0..payload_info.fields.len) |field_index| {
                                const committed = payload_info.fields.get(@intCast(field_index));
                                if (committed.index >= tag.payload_ids.len) {
                                    glueInvariant("tag payload field original index {d} out of bounds for {d} payloads", .{ committed.index, tag.payload_ids.len });
                                }
                                const slot = try self.childSlotFor(store, tag.payload_ids[committed.index], committed.layout);
                                tag.payload_ids[committed.index] = slot.entry;
                                try slots.append(self.gpa, slot);
                            }
                        },
                    }
                }
                self.entries.items[@intCast(entry_idx)].abi = try self.abiForLayout(store, layout_idx, self.entries.items[@intCast(entry_idx)].repr);
                for (slots.items) |slot| try self.attachEntryLayout(store, slot.entry, slot.layout_idx);
            },
            .list => |list_repr| {
                const elem_layout: layout.Idx = switch (layout_val.tag) {
                    .list => layout_val.getIdx(),
                    .hole => unreachable, // glue reads only host-boundary layouts, and a hole appears only in a demand-shaped specialization's parameters
                    .list_of_zst => .zst,
                    .scalar, .box, .box_of_zst, .struct_, .closure, .erased_callable, .zst, .tag_union, .ptr, .dynamic => glueInvariant("list glue type reached ABI attachment with {s} layout", .{@tagName(layout_val.tag)}),
                };
                const slot = try self.childSlotFor(store, list_repr.elem_id, elem_layout);
                self.entries.items[@intCast(entry_idx)].repr.list.elem_id = slot.entry;
                self.entries.items[@intCast(entry_idx)].abi = try self.abiForLayout(store, layout_idx, self.entries.items[@intCast(entry_idx)].repr);
                try self.attachEntryLayout(store, slot.entry, slot.layout_idx);
            },
            .box => |box_repr| {
                if (layout_val.tag == .erased_callable) {
                    // The compiler committed `Box(fn)` as the callable's own
                    // layout: one erased-callable allocation whose data
                    // pointer is the callable. The host sees that callable,
                    // so this entry becomes it, keeping the payload's
                    // signature; a box the compiler kept as a box cell (one
                    // over a nominal whose backing is a function) takes the
                    // ordinary path below.
                    const inner = self.entries.items[@intCast(box_repr.inner_id)].repr;
                    if (inner != .erased_callable) {
                        glueInvariant("box glue type id {d} committed as an erased callable over a non-function payload", .{entry_idx});
                    }
                    const signature: ?CollectedFunctionSignature = if (inner.erased_callable.signature) |known| .{
                        .arg_ids = try self.gpa.dupe(u64, known.arg_ids),
                        .ret_id = known.ret_id,
                    } else null;
                    self.entries.items[@intCast(entry_idx)].repr = .{ .erased_callable = .{ .signature = signature } };
                    self.entries.items[@intCast(entry_idx)].abi = try self.abiForLayout(store, layout_idx, self.entries.items[@intCast(entry_idx)].repr);
                    try self.attachEntryLayout(store, box_repr.inner_id, layout_idx);
                    return;
                }
                const inner_layout: layout.Idx = switch (layout_val.tag) {
                    .box => layout_val.getIdx(),
                    .box_of_zst => .zst,
                    .scalar, .list, .list_of_zst, .struct_, .closure, .zst, .hole, .tag_union, .ptr, .dynamic, .erased_callable => glueInvariant("box glue type reached ABI attachment with {s} layout", .{@tagName(layout_val.tag)}),
                };
                const slot = try self.childSlotFor(store, box_repr.inner_id, inner_layout);
                self.entries.items[@intCast(entry_idx)].repr.box.inner_id = slot.entry;
                self.entries.items[@intCast(entry_idx)].abi = try self.abiForLayout(store, layout_idx, self.entries.items[@intCast(entry_idx)].repr);
                try self.attachEntryLayout(store, slot.entry, slot.layout_idx);
            },
            .erased_callable => {
                if (layout_val.tag != .erased_callable) {
                    glueInvariant("function glue type id {d} reached ABI attachment with {s} layout", .{ entry_idx, @tagName(layout_val.tag) });
                }
                self.entries.items[@intCast(entry_idx)].abi = try self.abiForLayout(store, layout_idx, self.entries.items[@intCast(entry_idx)].repr);
            },
            .unknown => unreachable, // answered before the committed layout is read
            .unit,
            .bool_,
            .dec,
            .f32_,
            .f64_,
            .i8_,
            .i16_,
            .i32_,
            .i64_,
            .i128_,
            .u8_,
            .u16_,
            .u32_,
            .u64_,
            .u128_,
            .u8x16,
            .i8x16,
            .u16x8,
            .i16x8,
            .u32x4,
            .i32x4,
            .u64x2,
            .i64x2,
            .str_,
            => {
                if (layoutIsBox(layout_val)) {
                    glueInvariant("by-value glue type id {d} reached ABI attachment through an unwrapped boxed slot", .{entry_idx});
                }
                self.entries.items[@intCast(entry_idx)].abi = try self.abiForLayout(store, layout_idx, self.entries.items[@intCast(entry_idx)].repr);
            },
        }
    }

    /// Rebuild a record's reflected field list in committed memory order and
    /// resolve each named field's child slot.
    ///
    /// Named fields are matched to committed fields by original index (their
    /// lexicographic position in the record row, which is also their index in
    /// `fields`). Committed padding fields are the unnamed `_` spacers of a
    /// declared-order nominal record: zero-sized ones are layout markers only
    /// and are dropped, nonzero ones become byte arrays named by their
    /// declaration ordinal. Emitters render fields in this order, and
    /// `abiRecordDetails` reads the same list.
    fn recordFieldsInCommittedOrder(
        self: *TypeTable,
        store: *const layout.Store,
        layout_val: layout.Layout,
        fields: []const CollectedRecordField,
        slots: *std.ArrayList(ChildSlot),
    ) Allocator.Error![]const CollectedRecordField {
        const struct_idx = layout_val.getStruct().idx;
        const info = store.getStructInfo(layout_val);
        const committed = try self.gpa.alloc(CollectedRecordField, info.fields.len);
        var populated: usize = 0;
        errdefer self.freeCollectedRecordFields(committed, populated);

        var padding_ordinal: usize = 0;
        var named_count: usize = 0;
        for (0..info.fields.len) |position| {
            const committed_field = info.fields.get(@intCast(position));
            if (committed_field.is_padding) {
                const ordinal = padding_ordinal;
                padding_ordinal += 1;
                const size32 = store.getStructFieldSizeAt(struct_idx, @intCast(position), .u32);
                const size64 = store.getStructFieldSizeAt(struct_idx, @intCast(position), .u64);
                if (size32 == 0 and size64 == 0) continue;
                committed[populated] = .{
                    .name = try std.fmt.allocPrint(self.gpa, "_pad{d}", .{ordinal}),
                    .type_id = 0,
                    .original_index = committed_field.index,
                    .is_padding = true,
                };
                populated += 1;
                continue;
            }
            named_count += 1;
            if (committed_field.index >= fields.len or fields[committed_field.index].original_index != committed_field.index) {
                glueInvariant("committed record field original index {d} missing from {d} reflected fields", .{ committed_field.index, fields.len });
            }
            const semantic = fields[committed_field.index];
            const slot = try self.childSlotFor(store, semantic.type_id, committed_field.layout);
            try slots.append(self.gpa, slot);
            committed[populated] = .{
                .name = try self.gpa.dupe(u8, semantic.name),
                .type_id = slot.entry,
                .original_index = committed_field.index,
                .is_padding = false,
            };
            populated += 1;
        }
        if (named_count != fields.len) {
            glueInvariant("record committed field count mismatch: expected {d}, found {d}", .{ fields.len, named_count });
        }

        if (populated == committed.len) return committed;
        return try self.gpa.realloc(committed, populated);
    }

    fn abiForLayout(
        self: *TypeTable,
        store: *const layout.Store,
        layout_idx: layout.Idx,
        repr: CollectedTypeRepr,
    ) Allocator.Error!CollectedAbiLayout {
        const layout_val = store.getLayout(layout_idx);
        const details = if (repr == .record)
            try self.abiRecordDetails(store, layout_val, repr.record)
        else if (repr == .tag_union)
            try self.abiTagUnionDetails(store, layout_val, repr.tag_union)
        else
            CollectedAbiLayoutDetails.builtin;
        return .{
            .size_align = abiSizeAlign(store, layout_val),
            .contains_refcounted = store.layoutContainsRefcounted(layout_val),
            .details = details,
        };
    }

    fn abiSizeAlign(store: *const layout.Store, layout_val: layout.Layout) CollectedAbiSizeAlign {
        return .{
            .size32 = store.sizeAt(layout_val, .u32),
            .alignment32 = layout_val.alignment(.u32).toByteUnits(),
            .size64 = store.sizeAt(layout_val, .u64),
            .alignment64 = layout_val.alignment(.u64).toByteUnits(),
        };
    }

    fn abiRecordDetails(
        self: *TypeTable,
        store: *const layout.Store,
        layout_val: layout.Layout,
        rec: anytype,
    ) Allocator.Error!CollectedAbiLayoutDetails {
        if (layout_val.tag == .zst) {
            return .{ .record = &.{} };
        }
        if (layout_val.tag != .struct_) {
            glueInvariant("record glue type reached ABI attachment with {s} layout", .{@tagName(layout_val.tag)});
        }

        const struct_idx = layout_val.getStruct().idx;
        const info = store.getStructInfo(layout_val);
        const fields = try self.gpa.alloc(CollectedAbiFieldLayout, info.fields.len);
        var populated: usize = 0;
        errdefer {
            for (fields[0..populated]) |field| self.freeDuped(field.name);
            self.gpa.free(fields);
        }

        var prev_offset32: u64 = 0;
        var prev_offset64: u64 = 0;
        for (0..info.fields.len) |field_index| {
            const committed = info.fields.get(@intCast(field_index));
            const size32 = store.getStructFieldSizeByOriginalIndexAt(struct_idx, committed.index, .u32);
            const size64 = store.getStructFieldSizeByOriginalIndexAt(struct_idx, committed.index, .u64);
            // The layout store commits declared-order padding fields verbatim,
            // including zero-sized markers like `_ : {}`. Glue's reflected field
            // list drops those (they are layout markers only), so skip them here
            // too: emitters render padding as nonzero byte arrays per width.
            if (committed.is_padding and size32 == 0 and size64 == 0) continue;
            const semantic = recordFieldByOriginalIndex(rec.fields, committed.index) orelse
                glueInvariant("record ABI field original index {d} missing from reflected fields", .{committed.index});
            const field_layout = store.getLayout(committed.layout);
            const field_alignment32: u64 = if (committed.is_padding) 1 else field_layout.alignment(.u32).toByteUnits();
            const field_alignment64: u64 = if (committed.is_padding) 1 else field_layout.alignment(.u64).toByteUnits();
            fields[populated] = .{
                .name = try self.gpa.dupe(u8, semantic.name),
                .type_id = semantic.type_id,
                .original_index = committed.index,
                .is_padding = committed.is_padding,
                .offset32 = store.getStructFieldOffsetByOriginalIndexAt(struct_idx, committed.index, .u32),
                .offset64 = store.getStructFieldOffsetByOriginalIndexAt(struct_idx, committed.index, .u64),
                .size32 = size32,
                .alignment32 = field_alignment32,
                .size64 = size64,
                .alignment64 = field_alignment64,
            };
            assertCommittedFieldOrder(fields[populated], &prev_offset32, &prev_offset64);
            populated += 1;
        }

        const emitted = if (populated == fields.len)
            fields
        else
            try self.gpa.realloc(fields, populated);
        return .{ .record = emitted };
    }

    /// Emitters iterate ABI field lists in the given (committed) order without
    /// re-sorting, so that order must be valid at both pointer widths, and
    /// zero-sized padding must never be emitted (emitters render padding as
    /// nonzero byte arrays per width).
    fn assertCommittedFieldOrder(
        field: CollectedAbiFieldLayout,
        prev_offset32: *u64,
        prev_offset64: *u64,
    ) void {
        if (field.offset32 < prev_offset32.* or field.offset64 < prev_offset64.*) {
            glueInvariant(
                "committed struct field offsets must be non-decreasing at both pointer widths (field '{s}' at offset32={d} offset64={d})",
                .{ field.name, field.offset32, field.offset64 },
            );
        }
        prev_offset32.* = field.offset32;
        prev_offset64.* = field.offset64;
        if (field.is_padding and (field.size32 == 0 or field.size64 == 0)) {
            glueInvariant("zero-sized padding field '{s}' committed to glue ABI layout", .{field.name});
        }
    }

    fn recordFieldByOriginalIndex(
        fields: []const CollectedRecordField,
        original_index: u64,
    ) ?CollectedRecordField {
        for (fields) |field| {
            if (field.original_index == original_index) return field;
        }
        return null;
    }

    fn abiTagUnionDetails(
        self: *TypeTable,
        store: *const layout.Store,
        layout_val: layout.Layout,
        tu: anytype,
    ) Allocator.Error!CollectedAbiLayoutDetails {
        if (layout_val.tag == .zst) {
            return .{ .tag_union = .{
                .discriminant_size = 0,
                .discriminant_offset32 = 0,
                .discriminant_offset64 = 0,
                .has_payload = false,
                .tags = try self.abiZeroSizedTagLayouts(tu),
            } };
        }
        if (layout_val.tag != .tag_union) {
            glueInvariant("tag-union glue type reached ABI attachment with {s} layout", .{@tagName(layout_val.tag)});
        }

        const info = store.getTagUnionInfo(layout_val);
        if (info.variants.len != tu.tags.len) {
            glueInvariant("tag-union ABI variant count {d} differed from reflected tag count {d}", .{ info.variants.len, tu.tags.len });
        }

        const tags = try self.gpa.alloc(CollectedAbiTagLayout, tu.tags.len);
        var populated: usize = 0;
        errdefer {
            for (tags[0..populated]) |tag| {
                self.freeDuped(tag.name);
                self.gpa.free(tag.payload_ids);
                self.freeAbiFieldLayouts(tag.payload_fields);
            }
            self.gpa.free(tags);
        }

        var has_payload = false;
        for (tu.tags, 0..) |tag, i| {
            const variant_layout_idx = info.variants.get(@intCast(i)).payload_layout;
            const variant_layout = store.getLayout(variant_layout_idx);
            tags[i] = .{
                .name = try self.gpa.dupe(u8, tag.name),
                .payload_ids = try self.gpa.dupe(u64, tag.payload_ids),
                .payload_fields = try self.abiPayloadFields(store, variant_layout, tag.payload_ids),
                .discriminant = @intCast(i),
                .payload_size32 = store.sizeAt(variant_layout, .u32),
                .payload_alignment32 = variant_layout.alignment(.u32).toByteUnits(),
                .payload_size64 = store.sizeAt(variant_layout, .u64),
                .payload_alignment64 = variant_layout.alignment(.u64).toByteUnits(),
            };
            has_payload = has_payload or tags[i].payload_size32 > 0 or tags[i].payload_size64 > 0;
            populated += 1;
        }

        return .{ .tag_union = .{
            .discriminant_size = info.data.discriminant_size,
            .discriminant_offset32 = info.data.discriminant_offset.get(.u32),
            .discriminant_offset64 = info.data.discriminant_offset.get(.u64),
            .has_payload = has_payload,
            .tags = tags,
        } };
    }

    fn abiPayloadFields(
        self: *TypeTable,
        store: *const layout.Store,
        payload_layout: layout.Layout,
        payload_ids: []const u64,
    ) Allocator.Error![]const CollectedAbiFieldLayout {
        if (payload_ids.len <= 1 or payload_layout.tag == .zst) {
            return &.{};
        }
        if (payload_layout.tag != .struct_) {
            glueInvariant("multi-payload tag variant reached ABI attachment with {s} payload layout", .{@tagName(payload_layout.tag)});
        }

        const struct_idx = payload_layout.getStruct().idx;
        const info = store.getStructInfo(payload_layout);
        const fields = try self.gpa.alloc(CollectedAbiFieldLayout, info.fields.len);
        var populated: usize = 0;
        errdefer {
            for (fields[0..populated]) |field| self.freeDuped(field.name);
            self.gpa.free(fields);
        }

        var prev_offset32: u64 = 0;
        var prev_offset64: u64 = 0;
        for (0..info.fields.len) |field_index| {
            const committed = info.fields.get(@intCast(field_index));
            const original_index: usize = @intCast(committed.index);
            if (original_index >= payload_ids.len) {
                glueInvariant("tag payload field original index {d} out of bounds for {d} payloads", .{ committed.index, payload_ids.len });
            }
            const size32 = store.getStructFieldSizeByOriginalIndexAt(struct_idx, committed.index, .u32);
            const size64 = store.getStructFieldSizeByOriginalIndexAt(struct_idx, committed.index, .u64);
            // Mirror abiRecordDetails: zero-sized committed padding is a layout
            // marker only and must not reach emitters.
            if (committed.is_padding and size32 == 0 and size64 == 0) continue;
            const field_layout = store.getLayout(committed.layout);
            fields[populated] = .{
                .name = try std.fmt.allocPrint(self.gpa, "_{d}", .{committed.index}),
                .type_id = payload_ids[original_index],
                .original_index = committed.index,
                .is_padding = committed.is_padding,
                .offset32 = store.getStructFieldOffsetByOriginalIndexAt(struct_idx, committed.index, .u32),
                .offset64 = store.getStructFieldOffsetByOriginalIndexAt(struct_idx, committed.index, .u64),
                .size32 = size32,
                .alignment32 = if (committed.is_padding) 1 else field_layout.alignment(.u32).toByteUnits(),
                .size64 = size64,
                .alignment64 = if (committed.is_padding) 1 else field_layout.alignment(.u64).toByteUnits(),
            };
            assertCommittedFieldOrder(fields[populated], &prev_offset32, &prev_offset64);
            populated += 1;
        }

        const emitted = if (populated == fields.len)
            fields
        else
            try self.gpa.realloc(fields, populated);
        return emitted;
    }

    fn abiZeroSizedTagLayouts(self: *TypeTable, tu: anytype) Allocator.Error![]const CollectedAbiTagLayout {
        const tags = try self.gpa.alloc(CollectedAbiTagLayout, tu.tags.len);
        var populated: usize = 0;
        errdefer {
            for (tags[0..populated]) |tag| {
                self.freeDuped(tag.name);
                self.gpa.free(tag.payload_ids);
                self.freeAbiFieldLayouts(tag.payload_fields);
            }
            self.gpa.free(tags);
        }
        for (tu.tags, 0..) |tag, i| {
            tags[i] = .{
                .name = try self.gpa.dupe(u8, tag.name),
                .payload_ids = try self.gpa.dupe(u64, tag.payload_ids),
                .payload_fields = &.{},
                .discriminant = @intCast(i),
                .payload_size32 = 0,
                .payload_alignment32 = 1,
                .payload_size64 = 0,
                .payload_alignment64 = 1,
            };
            populated += 1;
        }
        return tags;
    }

    /// Convert a checked type into the representation of the type-table entry
    /// `entry_idx`, which is reserved and in progress.
    fn convertCheckedType(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        checked_type: CheckedArtifact.CheckedTypeId,
        entry_idx: u64,
    ) TypeTableError!CollectedTypeRepr {
        const payload = checkedTypePayload(artifact, checked_type);
        return switch (payload) {
            .pending => glueInvariant("pending checked type reached glue type table", .{}),
            .field_kind, .err => glueInvariant("erroneous checked type reached glue type table", .{}),
            .flex, .rigid => |variable| try convertTypeVariable(variable),
            .alias => |alias| try self.convertCheckedType(artifact, alias.backing, entry_idx),
            .record => |record| try self.convertRecord(artifact, record.fields, record.ext),
            .tuple => |items| try self.convertTuple(artifact, items),
            .nominal => |nominal| try self.convertNominal(artifact, nominal, entry_idx),
            .function => |func| try self.convertFunc(artifact, func),
            .empty_record, .empty_tag_union => .unit,
            .tag_union => |tag_union| try self.convertTagUnion(artifact, tag_union.tags, tag_union.ext),
        };
    }

    /// A checked type variable that checking left unresolved. One with a
    /// default has the representation `defaultedVariableRepr` assigns; one
    /// without has no committed layout, which `getOrInsert` answers according
    /// to the position of the type holding it.
    fn convertTypeVariable(variable: CheckedArtifact.CheckedTypeVariable) error{UnresolvedByValue}!CollectedTypeRepr {
        return defaultedVariableRepr(variable) orelse error.UnresolvedByValue;
    }

    fn convertNominal(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        nominal: CheckedArtifact.CheckedNominalType,
        entry_idx: u64,
    ) TypeTableError!CollectedTypeRepr {
        const display_name = TypeTable.getTypeDisplayName(artifact.canonical_names.typeNameText(nominal.name));

        if (nominal.builtin) |builtin_nominal| {
            switch (builtin_nominal) {
                .list => {
                    if (nominal.args.len >= 1) return .{ .list = .{
                        .elem_id = try self.getOrInsert(artifact, nominal.args[0], .heap_indirect),
                    } };
                    return .{ .unknown = .{ .name = try self.gpa.dupe(u8, "List") } };
                },
                .box => {
                    if (nominal.args.len >= 1) return .{ .box = .{
                        .inner_id = try self.getOrInsert(artifact, nominal.args[0], .heap_indirect),
                    } };
                    return .{ .unknown = .{ .name = try self.gpa.dupe(u8, "Box") } };
                },
                .parse_tag_union_spec,
                .fields,
                .field,
                => return .unit,
                // Preserve the nominal application and open its declaration
                // below so the generated representation retains its backing
                // tag union instantiated with these arguments.
                .try_, .iter, .stream => {},
                .dict,
                .set,
                .crypto_sha256_digest,
                .crypto_sha256_hasher,
                .crypto_blake3_digest,
                .crypto_blake3_hasher,
                => {},
                .str => return .str_,
                .bool => return .bool_,
                .dec => return .dec,
                .u8 => return .u8_,
                .u16 => return .u16_,
                .u32 => return .u32_,
                .u64 => return .u64_,
                .u128 => return .u128_,
                .i8 => return .i8_,
                .i16 => return .i16_,
                .i32 => return .i32_,
                .i64 => return .i64_,
                .i128 => return .i128_,
                .f32 => return .f32_,
                .f64 => return .f64_,
                .u8x16 => return .u8x16,
                .i8x16 => return .i8x16,
                .u16x8 => return .u16x8,
                .i16x8 => return .i16x8,
                .u32x4 => return .u32x4,
                .i32x4 => return .i32x4,
                .u64x2 => return .u64x2,
                .i64x2 => return .i64x2,
            }
        }

        const backing_repr = if (self.nominalDeclarationFor(artifact, nominal)) |lookup| open_blk: {
            // Open the declaration's backing TEMPLATE with the application's
            // args substituted for the declaration's formals (issue #9983).
            const decl = lookup.declaration;
            // Identify the open through the enclosing bindings, before this
            // open's bindings shadow anything.
            const ctx = try self.ctxForOpen(artifact, nominal, lookup);

            const resolved_args = try self.gpa.alloc(BoundSource, nominal.args.len);
            defer self.gpa.free(resolved_args);
            const saved = try self.gpa.alloc(?BoundSource, nominal.args.len);
            defer self.gpa.free(saved);
            const bound_formals = try self.gpa.alloc(bool, nominal.args.len);
            defer self.gpa.free(bound_formals);
            try self.bindNominalFormals(artifact, nominal, lookup, ctx, resolved_args, saved, bound_formals);
            defer self.restoreNominalFormals(lookup, saved, bound_formals);

            const prev_ctx = self.open_ctx;
            self.open_ctx = ctx;
            defer self.open_ctx = prev_ctx;

            // Register the open as in progress, so its backing's recursive
            // references resolve to `entry_idx`. That entry is this nominal's
            // own, or that of a nominal whose backing this one is
            // (`N0(p0) := T(p0)`), which has the same representation.
            try self.active_opens.append(self.gpa, .{ .ctx = ctx, .entry_idx = entry_idx });
            defer _ = self.active_opens.pop();

            // The backing may itself be a formal (`Wrapper(a) := a`), which the
            // bindings just established resolve to the application's argument.
            const backing = try self.substituteFormal(lookup.artifact, decl.backing);
            break :open_blk try self.convertCheckedType(backing.artifact, backing.checked_type, entry_idx);
        } else glueInvariant("nominal glue conversion could not find declaration backing", .{});

        if (backing_repr == .record) {
            // The nominal keeps its name over the backing's structural fields.
            // Memory order, including the padding spacers of a declared-order
            // nominal record, is attached from the committed layout.
            const rec = backing_repr.record;
            self.freeDuped(rec.name);
            return .{ .record = .{
                .name = try self.gpa.dupe(u8, display_name),
                .anonymous = false,
                .fields = rec.fields,
            } };
        }
        if (backing_repr == .tag_union) {
            const tu = backing_repr.tag_union;
            self.freeDuped(tu.name);
            return .{ .tag_union = .{
                .name = try self.gpa.dupe(u8, display_name),
                .tags = tu.tags,
            } };
        }
        return backing_repr;
    }

    const NominalDeclarationLookup = struct {
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        declaration: CheckedArtifact.CheckedNominalDeclaration,

        fn identity(self: NominalDeclarationLookup) NominalDeclIdentity {
            return .{
                .module = self.artifact.canonical_names.moduleIdentityBytes(self.declaration.nominal.module).*,
                .source_decl = self.declaration.nominal.source_decl,
            };
        }
    };

    /// Artifact-independent identity of a nominal declaration: its declaring
    /// module's content identity plus its source declaration. The artifact a
    /// lookup resolves through is not part of it, since self-contained
    /// artifacts embed copies of the imported declarations they use.
    const NominalDeclIdentity = struct {
        module: [32]u8,
        source_decl: u32,

        fn eql(a: NominalDeclIdentity, b: NominalDeclIdentity) bool {
            return a.source_decl == b.source_decl and std.mem.eql(u8, &a.module, &b.module);
        }
    };

    fn nominalDeclarationFor(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        nominal: CheckedArtifact.CheckedNominalType,
    ) ?NominalDeclarationLookup {
        // Self-contained artifacts embed a copy of every imported/builtin
        // nominal declaration they use, keyed by content identity. Resolve
        // locally first so no owner artifact must be loaded.
        const local_key = check.CanonicalNames.NominalTypeKey{
            .module = nominal.origin_module,
            .source_decl = nominal.source_decl,
        };
        if (artifact.checked_types.nominalDeclaration(local_key)) |declaration| {
            return .{ .artifact = artifact, .declaration = declaration };
        }
        return switch (nominal.representation) {
            .local_declaration => |declaration_id| .{
                .artifact = artifact,
                .declaration = artifact.checked_types.nominalDeclarationById(declaration_id),
            },
            .imported_declaration => |imported| blk: {
                const owner = self.artifacts_by_key.get(CheckedArtifact.importedNominalDeclarationModuleId(imported)) orelse
                    glueInvariant("imported nominal declaration referenced an artifact that glue did not load", .{});
                break :blk .{
                    .artifact = owner,
                    .declaration = owner.checked_types.nominalDeclarationById(imported.declaration),
                };
            },
            .local_box_payload_capability => |capability_ref| blk: {
                const capability = artifact.interface_capabilities.boxPayloadCapability(capability_ref.capability);
                const declaration = artifact.checked_types.nominalDeclaration(capability.nominal) orelse
                    glueInvariant("boxed payload capability referenced a nominal declaration that is not in the owner artifact", .{});
                break :blk .{ .artifact = artifact, .declaration = declaration };
            },
            .imported_box_payload_capability => |capability_ref| blk: {
                const owner = self.artifacts_by_key.get(CheckedArtifact.importedBoxPayloadCapabilityModuleId(capability_ref)) orelse
                    glueInvariant("imported boxed payload capability referenced an artifact that glue did not load", .{});
                const capability = owner.interface_capabilities.boxPayloadCapability(capability_ref.capability);
                const declaration = owner.checked_types.nominalDeclaration(capability.nominal) orelse
                    glueInvariant("imported boxed payload capability referenced a nominal declaration that is not in the owner artifact", .{});
                break :blk .{ .artifact = owner, .declaration = declaration };
            },
            .builtin,
            .opaque_without_backing,
            => null,
        };
    }

    fn convertRecord(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        fields: CheckedArtifact.CheckedRecordFields,
        ext: CheckedArtifact.CheckedTypeId,
    ) TypeTableError!CollectedTypeRepr {
        var all_fields = std.ArrayList(CheckedArtifact.CheckedRecordField).empty;
        defer all_fields.deinit(self.gpa);
        try appendRecordRowFields(self.gpa, artifact, fields, ext, &all_fields);
        sortRecordFieldsByName(artifact, all_fields.items);
        return self.convertRecordFields(artifact, all_fields.items);
    }

    /// Convert a record row whose fields are already in lexicographic order.
    /// Each field's `original_index` is that lexicographic position, which is
    /// the index the compiler commits alongside the field's memory slot.
    fn convertRecordFields(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        fields: []const CheckedArtifact.CheckedRecordField,
    ) TypeTableError!CollectedTypeRepr {
        if (fields.len == 0) return .unit;

        const collected_fields = try self.gpa.alloc(CollectedRecordField, fields.len);
        var populated: usize = 0;
        errdefer self.freeCollectedRecordFields(collected_fields, populated);
        for (fields, 0..) |field, i| {
            const field_name = artifact.canonical_names.recordFieldLabelText(field.name);
            // design.md "Field Kinds": `required` and `defaulted` fields hold
            // their value inline. Checking rejects optional fields in every
            // host-visible signature, so one reaching glue is a checker bug.
            // An undetermined or erroneous kind never has a committed slot.
            const type_id = switch (field.kind.tag) {
                .required, .defaulted => try self.getOrInsert(artifact, field.ty, .by_value),
                .optional => glueInvariant("optional record field '{s}' reached glue type conversion", .{field_name}),
                .undetermined, .err => return error.UnresolvedByValue,
            };
            collected_fields[i] = .{
                .name = try self.gpa.dupe(u8, field_name),
                .type_id = type_id,
                .original_index = @intCast(i),
            };
            populated += 1;
        }

        return .{ .record = .{
            .name = "",
            .anonymous = true,
            .fields = collected_fields,
        } };
    }

    /// Convert tuple elements as record fields with positional names
    /// (`_0`, `_1`, ...); `original_index` is the element position.
    fn convertTuple(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        elems: []const CheckedArtifact.CheckedTypeId,
    ) TypeTableError!CollectedTypeRepr {
        if (elems.len == 0) return .unit;

        const collected_fields = try self.gpa.alloc(CollectedRecordField, elems.len);
        var populated: usize = 0;
        errdefer self.freeCollectedRecordFields(collected_fields, populated);
        for (elems, 0..) |elem, i| {
            const type_id = try self.getOrInsert(artifact, elem, .by_value);
            collected_fields[i] = .{
                .name = try std.fmt.allocPrint(self.gpa, "_{d}", .{i}),
                .type_id = type_id,
                .original_index = @intCast(i),
            };
            populated += 1;
        }

        return .{ .record = .{
            .name = "",
            .anonymous = true,
            .fields = collected_fields,
        } };
    }

    fn convertTagUnion(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        tags: CheckedArtifact.CheckedTags,
        ext: CheckedArtifact.CheckedTypeId,
    ) TypeTableError!CollectedTypeRepr {
        var all_tags = std.ArrayList(CheckedArtifact.CheckedTag).empty;
        defer all_tags.deinit(self.gpa);
        try appendTagRowTags(self.gpa, artifact, tags, ext, &all_tags);

        if (all_tags.items.len == 0) return .unit;

        // Build sortable array of tag indices
        var tag_indices = try self.gpa.alloc(usize, all_tags.items.len);
        defer self.gpa.free(tag_indices);
        for (0..all_tags.items.len) |i| {
            tag_indices[i] = i;
        }

        // Sort by name (alphabetical = discriminant order)
        const SortCtx = struct {
            tags: []const CheckedArtifact.CheckedTag,
            names: *const CanonicalNameStore,

            pub fn lessThan(ctx: @This(), a: usize, b: usize) bool {
                return ctx.names.tagLabelTextLessThan(ctx.tags[a].name, ctx.tags[b].name);
            }
        };
        std.mem.sort(usize, tag_indices, SortCtx{ .tags = all_tags.items, .names = &artifact.canonical_names }, SortCtx.lessThan);

        // Collect tags in discriminant order.
        const collected_tags = try self.gpa.alloc(CollectedTagInfo, all_tags.items.len);
        var populated: usize = 0;
        errdefer {
            for (collected_tags[0..populated]) |tag| {
                self.freeDuped(tag.name);
                self.gpa.free(tag.payload_ids);
            }
            self.gpa.free(collected_tags);
        }

        // Also build auto-generated name from variant names joined with "Or"
        var name_len: usize = 0;
        for (tag_indices) |src_idx| {
            const nt = artifact.canonical_names.tagLabelText(all_tags.items[src_idx].name);
            name_len += nt.len;
        }
        // Add "Or" separators between names
        if (all_tags.items.len > 1) name_len += (all_tags.items.len - 1) * 2;
        const auto_name_buf: []u8 = try self.gpa.alloc(u8, name_len);
        errdefer self.gpa.free(auto_name_buf);
        var name_pos: usize = 0;

        for (tag_indices, 0..) |src_idx, dst_idx| {
            const tag = all_tags.items[src_idx];
            const name_text = artifact.canonical_names.tagLabelText(tag.name);

            const tag_args = tag.args;
            const payload_ids = try self.gpa.alloc(u64, tag_args.len);
            errdefer self.gpa.free(payload_ids);
            for (tag_args, 0..) |arg, i| {
                payload_ids[i] = try self.getOrInsert(artifact, arg, .by_value);
            }

            collected_tags[dst_idx] = .{
                .name = try self.gpa.dupe(u8, name_text),
                .payload_ids = payload_ids,
            };
            populated += 1;

            // Build auto-name
            if (auto_name_buf.len > 0) {
                if (dst_idx > 0) {
                    if (name_pos + 2 <= auto_name_buf.len) {
                        auto_name_buf[name_pos] = 'O';
                        auto_name_buf[name_pos + 1] = 'r';
                        name_pos += 2;
                    }
                }
                if (name_pos + name_text.len <= auto_name_buf.len) {
                    @memcpy(auto_name_buf[name_pos .. name_pos + name_text.len], name_text);
                    name_pos += name_text.len;
                }
            }
        }

        const auto_name: []const u8 = auto_name_buf[0..name_pos];

        return .{ .tag_union = .{
            .name = auto_name,
            .tags = collected_tags,
        } };
    }

    /// A function value is one erased-callable pointer; its argument and result
    /// entries are registered as roots so a host can invoke it, unless one of
    /// them has no standalone committed layout, in which case the signature is
    /// opaque. Whether it does is decided by attempting the registration, the
    /// same rule every other root follows, and undoing it on failure.
    fn convertFunc(
        self: *TypeTable,
        artifact: *const CheckedArtifact.CheckedModuleArtifact,
        func: CheckedArtifact.CheckedFunctionType,
    ) TypeTableError!CollectedTypeRepr {
        const mark = self.beginSpeculation();
        defer self.endSpeculation();
        const signature = self.signatureRoots(artifact, func) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.UnresolvedByValue => {
                self.rollbackSpeculation(mark);
                return .{ .erased_callable = .{ .signature = null } };
            },
        };
        return .{ .erased_callable = .{ .signature = signature } };
    }

    fn beginSpeculation(self: *TypeTable) SpeculationMark {
        self.speculation_depth += 1;
        return .{
            .entries_len = self.entries.items.len,
            .roots_len = self.roots.count(),
            .log_len = self.speculation_log.items.len,
        };
    }

    fn endSpeculation(self: *TypeTable) void {
        self.speculation_depth -= 1;
        if (self.speculation_depth == 0) self.speculation_log.clearRetainingCapacity();
    }

    /// Remove every entry, root, and memo key a speculation inserted, and
    /// discard the error message its failure recorded. Entries the speculation
    /// reached through the memo predate it and stay; only roots it added for
    /// them are removed, since their layouts come from their parents.
    fn rollbackSpeculation(self: *TypeTable, mark: SpeculationMark) void {
        for (self.speculation_log.items[mark.log_len..]) |inserted| {
            const removed = switch (inserted) {
                .var_map => |key| self.var_map.remove(key),
                .open_memo => |key| self.open_memo.remove(key),
            };
            std.debug.assert(removed);
        }
        self.speculation_log.shrinkRetainingCapacity(mark.log_len);
        for (self.entries.items[mark.entries_len..]) |entry| self.freeEntry(entry);
        self.entries.shrinkRetainingCapacity(mark.entries_len);
        self.roots.shrinkRetainingCapacity(mark.roots_len);
        if (self.unresolved_error) |message| {
            self.gpa.free(message);
            self.unresolved_error = null;
        }
    }

    /// Strip "Builtin." and "Num." prefixes from type names (mirrors TypeWriter.getDisplayName).
    pub fn getTypeDisplayName(raw_name: []const u8) []const u8 {
        if (std.mem.startsWith(u8, raw_name, "Builtin.")) {
            const without_builtin = raw_name[8..];
            if (std.mem.startsWith(u8, without_builtin, "Num.")) {
                return without_builtin[4..];
            }
            return without_builtin;
        }
        if (std.mem.startsWith(u8, raw_name, "Num.")) {
            return raw_name[4..];
        }
        return raw_name;
    }
};

const GlueFieldSlot = struct {
    ptr: [*]u8,
    layout_idx: layout.Idx,
};

const GlueAllocatedList = struct {
    list: RocList,
    bytes: ?[*]u8,
    elem_layout: layout.Idx,
    elem_size: usize,
};

const GlueRocValueWriter = struct {
    layouts: *const layout.Store,
    schemas: *const lir.CheckedPipeline.RuntimeValueSchemaStore,
    roc_ops: *builtins.host_abi.RocOps,

    fn recordField(
        self: *const GlueRocValueWriter,
        record_base: [*]u8,
        record_layout_idx: layout.Idx,
        record_type_name: []const u8,
        field_name: []const u8,
    ) GlueFieldSlot {
        const schema = self.schemas.record(record_type_name);
        const field_index = schema.fieldLogicalIndex(field_name) orelse
            glueInvariant("glue schema record '{s}' missing field '{s}'", .{ record_type_name, field_name });
        const record_layout = self.layouts.getLayout(record_layout_idx);
        if (record_layout.tag != .struct_) {
            glueInvariant("glue record '{s}' used non-struct layout {d}", .{ record_type_name, @backingInt(record_layout_idx) });
        }
        const offset = self.layouts.getStructFieldOffsetByOriginalIndex(record_layout.getStruct().idx, field_index);
        const field_layout = self.layouts.getStructFieldLayoutByOriginalIndex(record_layout.getStruct().idx, field_index);
        return .{
            .ptr = record_base + offset,
            .layout_idx = field_layout,
        };
    }

    fn tagIndex(self: *const GlueRocValueWriter, tag_union_type_name: []const u8, tag_name: []const u8) u32 {
        return self.schemas.tagUnion(tag_union_type_name).tagDiscriminant(tag_name) orelse
            glueInvariant("glue schema tag union '{s}' missing tag '{s}'", .{ tag_union_type_name, tag_name });
    }

    fn listElementLayout(self: *const GlueRocValueWriter, list_layout_idx: layout.Idx) layout.Idx {
        const list_layout = self.layouts.getLayout(list_layout_idx);
        return switch (list_layout.tag) {
            .list => list_layout.getIdx(),
            .hole => unreachable, // glue reads only host-boundary layouts, and a hole appears only in a demand-shaped specialization's parameters
            .list_of_zst => .zst,
            .scalar, .box, .box_of_zst, .struct_, .closure, .erased_callable, .zst, .tag_union, .ptr, .dynamic => glueInvariant("glue expected list layout, got {s}", .{@tagName(list_layout.tag)}),
        };
    }

    fn sizeOf(self: *const GlueRocValueWriter, layout_idx: layout.Idx) usize {
        return self.layouts.layoutSize(self.layouts.getLayout(layout_idx));
    }

    fn alignmentOf(self: *const GlueRocValueWriter, layout_idx: layout.Idx) usize {
        return self.layouts.layoutSizeAlign(self.layouts.getLayout(layout_idx)).alignment.toByteUnits();
    }

    fn allocateList(
        self: *const GlueRocValueWriter,
        list_layout_idx: layout.Idx,
        len: usize,
        elements_refcounted: bool,
    ) GlueAllocatedList {
        const elem_layout = self.listElementLayout(list_layout_idx);
        const elem_size = self.sizeOf(elem_layout);
        if (len == 0) {
            return .{
                .list = RocList.empty(),
                .bytes = null,
                .elem_layout = elem_layout,
                .elem_size = elem_size,
            };
        }
        if (elem_size == 0) {
            return .{
                .list = .{ .bytes = null, .length = len, .capacity_or_alloc_ptr = builtins.list.RocList.encodeCapacity(len) },
                .bytes = null,
                .elem_layout = elem_layout,
                .elem_size = elem_size,
            };
        }

        const elem_alignment = self.alignmentOf(elem_layout);
        const elem_alignment32 = std.math.cast(u32, elem_alignment) orelse
            glueInvariant("glue list element alignment {d} exceeds Roc allocation ABI", .{elem_alignment});
        const bytes = builtins.utils.allocateWithRefcount(
            len * elem_size,
            elem_alignment32,
            elements_refcounted,
            self.roc_ops,
        );
        return .{
            .list = .{
                .bytes = bytes,
                .length = len,
                .capacity_or_alloc_ptr = builtins.list.RocList.encodeCapacity(len),
            },
            .bytes = bytes,
            .elem_layout = elem_layout,
            .elem_size = elem_size,
        };
    }

    fn zeroValue(self: *const GlueRocValueWriter, ptr: [*]u8, layout_idx: layout.Idx) void {
        const size = self.sizeOf(layout_idx);
        if (size > 0) @memset(ptr[0..size], 0);
    }

    fn writeValue(_: *const GlueRocValueWriter, ptr: [*]u8, comptime T: type, value: T) void {
        const bytes = std.mem.asBytes(&value);
        @memcpy(ptr[0..bytes.len], bytes);
    }

    fn readValue(_: *const GlueRocValueWriter, ptr: [*]const u8, comptime T: type) T {
        const typed: *const T = @ptrCast(@alignCast(ptr));
        return typed.*;
    }

    fn writeField(
        self: *const GlueRocValueWriter,
        record_base: [*]u8,
        record_layout_idx: layout.Idx,
        record_type_name: []const u8,
        field_name: []const u8,
        comptime T: type,
        value: T,
    ) void {
        const slot = self.recordField(record_base, record_layout_idx, record_type_name, field_name);
        self.writeValue(slot.ptr, T, value);
    }

    fn variantPayloadLayout(self: *const GlueRocValueWriter, tag_union_layout_idx: layout.Idx, tag_index: u32) layout.Idx {
        const tag_union_layout = self.layouts.getLayout(tag_union_layout_idx);
        if (tag_union_layout.tag != .tag_union) {
            glueInvariant("glue expected tag-union layout, got {s}", .{@tagName(tag_union_layout.tag)});
        }
        const info = self.layouts.getTagUnionInfo(tag_union_layout);
        if (tag_index >= info.variants.len) {
            glueInvariant("glue tag index {d} out of bounds for layout {d}", .{ tag_index, @backingInt(tag_union_layout_idx) });
        }
        return info.variants.get(tag_index).payload_layout;
    }

    fn writeTagDiscriminant(self: *const GlueRocValueWriter, tag_union_base: [*]u8, tag_union_layout_idx: layout.Idx, tag_index: u32) void {
        const tag_union_layout = self.layouts.getLayout(tag_union_layout_idx);
        if (tag_union_layout.tag != .tag_union) {
            glueInvariant("glue expected tag-union layout, got {s}", .{@tagName(tag_union_layout.tag)});
        }
        self.layouts.getTagUnionInfo(tag_union_layout).data.writeDiscriminant(tag_union_base, tag_index, self.layouts.targetUsize());
    }

    fn readTagDiscriminant(self: *const GlueRocValueWriter, tag_union_base: [*]const u8, tag_union_layout_idx: layout.Idx) u64 {
        const tag_union_layout = self.layouts.getLayout(tag_union_layout_idx);
        if (tag_union_layout.tag != .tag_union) {
            glueInvariant("glue expected tag-union layout, got {s}", .{@tagName(tag_union_layout.tag)});
        }
        return self.layouts.getTagUnionInfo(tag_union_layout).data.readDiscriminant(@constCast(tag_union_base), self.layouts.targetUsize());
    }
};

const SMALL_STRING_SIZE = @sizeOf(RocStr);

/// Create a big RocStr from a slice (avoids small string encoding issues).
fn createBigRocStr(str: []const u8, roc_ops: *builtins.host_abi.RocOps) RocStr {
    if (str.len < SMALL_STRING_SIZE) {
        const first_element = builtins.utils.allocateWithRefcount(
            SMALL_STRING_SIZE,
            @sizeOf(usize),
            false,
            roc_ops,
        );
        @memcpy(first_element[0..str.len], str);
        @memset(first_element[str.len..SMALL_STRING_SIZE], 0);

        return RocStr{
            .bytes = first_element,
            .capacity_or_alloc_ptr = RocStr.encodeCapacity(SMALL_STRING_SIZE),
            .length = str.len,
        };
    } else {
        return RocStr.fromSlice(str, roc_ops);
    }
}

/// Write one RecordFieldInfo from collected field info.
fn writeRecordFieldInfo(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    elem_layout: layout.Idx,
    field: CollectedModuleTypeInfo.CollectedRecordFieldInfo,
) void {
    writer.zeroValue(value_base, elem_layout);
    writer.writeField(value_base, elem_layout, "RecordFieldInfo", "name", RocStr, createBigRocStr(field.name, writer.roc_ops));
    writer.writeField(value_base, elem_layout, "RecordFieldInfo", "type_str", RocStr, createBigRocStr(field.type_str, writer.roc_ops));
}

/// Build a RocList of `items`, writing each element with
/// `writeItem(writer, element_base, element_layout, item)`.
fn buildRocList(
    writer: *const GlueRocValueWriter,
    items: anytype,
    list_layout: layout.Idx,
    comptime writeItem: anytype,
) RocList {
    const allocated = writer.allocateList(list_layout, items.len, true);
    if (allocated.bytes == null) return allocated.list;
    for (items, 0..) |item, i| {
        writeItem(writer, allocated.bytes.? + i * allocated.elem_size, allocated.elem_layout, item);
    }
    return allocated.list;
}

/// Build a RocList of u64 from a slice of u64.
fn buildU64RocList(
    writer: *const GlueRocValueWriter,
    ids: []const u64,
    list_layout: layout.Idx,
) RocList {
    const allocated = writer.allocateList(list_layout, ids.len, false);
    if (allocated.bytes == null) return allocated.list;
    if (allocated.elem_size != @sizeOf(u64)) {
        glueInvariant("glue U64 list element layout had size {d}", .{allocated.elem_size});
    }
    const bytes = allocated.bytes.?;
    const ptr: [*]u64 = @ptrCast(@alignCast(bytes));
    for (ids, 0..) |id, i| {
        ptr[i] = id;
    }
    return allocated.list;
}

fn writeRecordFieldTypeRepr(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    record_field_layout: layout.Idx,
    field: CollectedRecordField,
) void {
    writer.zeroValue(value_base, record_field_layout);
    writer.writeField(value_base, record_field_layout, "RecordField", "is_padding", bool, field.is_padding);
    writer.writeField(value_base, record_field_layout, "RecordField", "name", RocStr, createBigRocStr(field.name, writer.roc_ops));
    writer.writeField(value_base, record_field_layout, "RecordField", "type_id", u64, field.type_id);
}

fn writeTagVariant(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    tag_variant_layout: layout.Idx,
    tag: CollectedTagInfo,
) void {
    writer.zeroValue(value_base, tag_variant_layout);
    const payload_slot = writer.recordField(value_base, tag_variant_layout, "TagVariant", "payload");
    writer.writeField(value_base, tag_variant_layout, "TagVariant", "name", RocStr, createBigRocStr(tag.name, writer.roc_ops));
    writer.writeField(value_base, tag_variant_layout, "TagVariant", "payload", RocList, buildU64RocList(writer, tag.payload_ids, payload_slot.layout_idx));
}

fn writeAbiFieldLayout(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    abi_field_layout: layout.Idx,
    field: CollectedAbiFieldLayout,
) void {
    writer.zeroValue(value_base, abi_field_layout);
    writer.writeField(value_base, abi_field_layout, "AbiFieldLayout", "alignment32", u64, field.alignment32);
    writer.writeField(value_base, abi_field_layout, "AbiFieldLayout", "alignment64", u64, field.alignment64);
    writer.writeField(value_base, abi_field_layout, "AbiFieldLayout", "is_padding", bool, field.is_padding);
    writer.writeField(value_base, abi_field_layout, "AbiFieldLayout", "name", RocStr, createBigRocStr(field.name, writer.roc_ops));
    writer.writeField(value_base, abi_field_layout, "AbiFieldLayout", "offset32", u64, field.offset32);
    writer.writeField(value_base, abi_field_layout, "AbiFieldLayout", "offset64", u64, field.offset64);
    writer.writeField(value_base, abi_field_layout, "AbiFieldLayout", "original_index", u64, field.original_index);
    writer.writeField(value_base, abi_field_layout, "AbiFieldLayout", "size32", u64, field.size32);
    writer.writeField(value_base, abi_field_layout, "AbiFieldLayout", "size64", u64, field.size64);
    writer.writeField(value_base, abi_field_layout, "AbiFieldLayout", "type_id", u64, field.type_id);
}

fn writeAbiTagLayout(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    abi_tag_layout: layout.Idx,
    tag: CollectedAbiTagLayout,
) void {
    writer.zeroValue(value_base, abi_tag_layout);
    const payload_slot = writer.recordField(value_base, abi_tag_layout, "AbiTagLayout", "payload");
    const payload_fields_slot = writer.recordField(value_base, abi_tag_layout, "AbiTagLayout", "payload_fields");
    writer.writeField(value_base, abi_tag_layout, "AbiTagLayout", "discriminant", u64, tag.discriminant);
    writer.writeField(value_base, abi_tag_layout, "AbiTagLayout", "name", RocStr, createBigRocStr(tag.name, writer.roc_ops));
    writer.writeField(value_base, abi_tag_layout, "AbiTagLayout", "payload", RocList, buildU64RocList(writer, tag.payload_ids, payload_slot.layout_idx));
    writer.writeField(value_base, abi_tag_layout, "AbiTagLayout", "payload_fields", RocList, buildRocList(writer, tag.payload_fields, payload_fields_slot.layout_idx, writeAbiFieldLayout));
    writer.writeField(value_base, abi_tag_layout, "AbiTagLayout", "payload_alignment32", u64, tag.payload_alignment32);
    writer.writeField(value_base, abi_tag_layout, "AbiTagLayout", "payload_alignment64", u64, tag.payload_alignment64);
    writer.writeField(value_base, abi_tag_layout, "AbiTagLayout", "payload_size32", u64, tag.payload_size32);
    writer.writeField(value_base, abi_tag_layout, "AbiTagLayout", "payload_size64", u64, tag.payload_size64);
}

fn writeAbiLayoutDetails(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    details_layout: layout.Idx,
    details: CollectedAbiLayoutDetails,
) void {
    writer.zeroValue(value_base, details_layout);
    switch (details) {
        .builtin => {
            writer.writeTagDiscriminant(value_base, details_layout, writer.tagIndex("AbiLayoutDetails", "AbiBuiltin"));
        },
        .record => |fields| {
            const tag_index = writer.tagIndex("AbiLayoutDetails", "AbiRecord");
            const payload_layout = writer.variantPayloadLayout(details_layout, tag_index);
            writer.zeroValue(value_base, payload_layout);
            const fields_slot = writer.recordField(value_base, payload_layout, "AbiRecordLayout", "fields");
            writer.writeField(value_base, payload_layout, "AbiRecordLayout", "fields", RocList, buildRocList(writer, fields, fields_slot.layout_idx, writeAbiFieldLayout));
            writer.writeTagDiscriminant(value_base, details_layout, tag_index);
        },
        .tag_union => |tu| {
            const tag_index = writer.tagIndex("AbiLayoutDetails", "AbiTagUnion");
            const payload_layout = writer.variantPayloadLayout(details_layout, tag_index);
            writer.zeroValue(value_base, payload_layout);
            const tags_slot = writer.recordField(value_base, payload_layout, "AbiTagUnionLayout", "tags");
            writer.writeField(value_base, payload_layout, "AbiTagUnionLayout", "discriminant_offset32", u64, tu.discriminant_offset32);
            writer.writeField(value_base, payload_layout, "AbiTagUnionLayout", "discriminant_offset64", u64, tu.discriminant_offset64);
            writer.writeField(value_base, payload_layout, "AbiTagUnionLayout", "discriminant_size", u64, tu.discriminant_size);
            writer.writeField(value_base, payload_layout, "AbiTagUnionLayout", "has_payload", bool, tu.has_payload);
            writer.writeField(value_base, payload_layout, "AbiTagUnionLayout", "tags", RocList, buildRocList(writer, tu.tags, tags_slot.layout_idx, writeAbiTagLayout));
            writer.writeTagDiscriminant(value_base, details_layout, tag_index);
        },
    }
}

fn writeAbiLayout(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    abi_layout_idx: layout.Idx,
    abi: CollectedAbiLayout,
) void {
    writer.zeroValue(value_base, abi_layout_idx);
    const details_slot = writer.recordField(value_base, abi_layout_idx, "AbiLayout", "details");
    writer.writeField(value_base, abi_layout_idx, "AbiLayout", "alignment32", u64, abi.size_align.alignment32);
    writer.writeField(value_base, abi_layout_idx, "AbiLayout", "alignment64", u64, abi.size_align.alignment64);
    writer.writeField(value_base, abi_layout_idx, "AbiLayout", "contains_refcounted", bool, abi.contains_refcounted);
    writeAbiLayoutDetails(writer, details_slot.ptr, details_slot.layout_idx, abi.details);
    writer.writeField(value_base, abi_layout_idx, "AbiLayout", "size32", u64, abi.size_align.size32);
    writer.writeField(value_base, abi_layout_idx, "AbiLayout", "size64", u64, abi.size_align.size64);
}

fn writeHostRcPlan(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    rc_layout_idx: layout.Idx,
    plan: HostRcPlan,
) void {
    writer.zeroValue(value_base, rc_layout_idx);
    const tag_name: []const u8 = switch (plan) {
        .noop => "RcNoop",
        .refcounted => "RcRefcounted",
        .roc_released => "RcRocReleased",
    };
    writer.writeTagDiscriminant(value_base, rc_layout_idx, writer.tagIndex("HostRcPlan", tag_name));
}

/// Serialize a CollectedTypeRepr into the exact committed TypeRepr layout.
fn writeTypeRepr(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    type_repr_layout: layout.Idx,
    entry: CollectedTypeRepr,
) void {
    writer.zeroValue(value_base, type_repr_layout);

    const tag_name: []const u8 = switch (entry) {
        .bool_ => "RocBool",
        .box => |box| {
            const tag_index = writer.tagIndex("TypeRepr", "RocBox");
            writer.writeValue(value_base, u64, box.inner_id);
            writer.writeTagDiscriminant(value_base, type_repr_layout, tag_index);
            return;
        },
        .dec => "RocDec",
        .f32_ => "RocF32",
        .f64_ => "RocF64",
        .i8_ => "RocI8",
        .i16_ => "RocI16",
        .i32_ => "RocI32",
        .i64_ => "RocI64",
        .i128_ => "RocI128",
        .u8_ => "RocU8",
        .u16_ => "RocU16",
        .u32_ => "RocU32",
        .u64_ => "RocU64",
        .u128_ => "RocU128",
        .u8x16 => "RocU8x16",
        .i8x16 => "RocI8x16",
        .u16x8 => "RocU16x8",
        .i16x8 => "RocI16x8",
        .u32x4 => "RocU32x4",
        .i32x4 => "RocI32x4",
        .u64x2 => "RocU64x2",
        .i64x2 => "RocI64x2",
        .str_ => "RocStr",
        .unit => "RocUnit",
        .erased_callable => |callable| {
            const tag_index = writer.tagIndex("TypeRepr", "RocErasedCallable");
            const signature_layout = writer.variantPayloadLayout(type_repr_layout, tag_index);
            writeCallableSignature(writer, value_base, signature_layout, callable.signature);
            writer.writeTagDiscriminant(value_base, type_repr_layout, tag_index);
            return;
        },
        .list => |list| {
            const tag_index = writer.tagIndex("TypeRepr", "RocList");
            _ = writer.variantPayloadLayout(type_repr_layout, tag_index);
            writer.writeValue(value_base, u64, list.elem_id);
            writer.writeTagDiscriminant(value_base, type_repr_layout, tag_index);
            return;
        },
        .record => |rec| {
            const tag_index = writer.tagIndex("TypeRepr", "RocRecord");
            const payload_layout = writer.variantPayloadLayout(type_repr_layout, tag_index);
            writer.zeroValue(value_base, payload_layout);
            const fields_slot = writer.recordField(value_base, payload_layout, "RecordRepr", "fields");
            writer.writeField(value_base, payload_layout, "RecordRepr", "anonymous", bool, rec.anonymous);
            writer.writeField(value_base, payload_layout, "RecordRepr", "fields", RocList, buildRocList(writer, rec.fields, fields_slot.layout_idx, writeRecordFieldTypeRepr));
            writer.writeField(value_base, payload_layout, "RecordRepr", "name", RocStr, createBigRocStr(rec.name, writer.roc_ops));
            writer.writeTagDiscriminant(value_base, type_repr_layout, tag_index);
            return;
        },
        .tag_union => |tu| {
            const tag_index = writer.tagIndex("TypeRepr", "RocTagUnion");
            const payload_layout = writer.variantPayloadLayout(type_repr_layout, tag_index);
            writer.zeroValue(value_base, payload_layout);
            const tags_slot = writer.recordField(value_base, payload_layout, "TagUnionRepr", "tags");
            writer.writeField(value_base, payload_layout, "TagUnionRepr", "name", RocStr, createBigRocStr(tu.name, writer.roc_ops));
            writer.writeField(value_base, payload_layout, "TagUnionRepr", "tags", RocList, buildRocList(writer, tu.tags, tags_slot.layout_idx, writeTagVariant));
            writer.writeTagDiscriminant(value_base, type_repr_layout, tag_index);
            return;
        },
        .unknown => |unknown| {
            const tag_index = writer.tagIndex("TypeRepr", "RocUnknown");
            _ = writer.variantPayloadLayout(type_repr_layout, tag_index);
            writer.writeValue(value_base, RocStr, createBigRocStr(unknown.name, writer.roc_ops));
            writer.writeTagDiscriminant(value_base, type_repr_layout, tag_index);
            return;
        },
    };
    writer.writeTagDiscriminant(value_base, type_repr_layout, writer.tagIndex("TypeRepr", tag_name));
}

fn writeTypeInfo(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    type_info_layout: layout.Idx,
    entry: CollectedTypeInfo,
) void {
    const abi = entry.abi orelse glueInvariant("TypeInfo row reached writer without ABI metadata", .{});
    writer.zeroValue(value_base, type_info_layout);
    const layout_slot = writer.recordField(value_base, type_info_layout, "TypeInfo", "layout");
    const rc_slot = writer.recordField(value_base, type_info_layout, "TypeInfo", "rc");
    const repr_slot = writer.recordField(value_base, type_info_layout, "TypeInfo", "repr");
    writeAbiLayout(writer, layout_slot.ptr, layout_slot.layout_idx, abi);
    writeHostRcPlan(writer, rc_slot.ptr, rc_slot.layout_idx, entry.rc);
    writeTypeRepr(writer, repr_slot.ptr, repr_slot.layout_idx, entry.repr);
    writer.writeField(value_base, type_info_layout, "TypeInfo", "shape_id", u64, entry.shape_id);
}

fn writeFunctionInfo(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    elem_layout: layout.Idx,
    func: CollectedModuleTypeInfo.CollectedFunctionInfo,
) void {
    writer.zeroValue(value_base, elem_layout);
    writer.writeField(value_base, elem_layout, "FunctionInfo", "name", RocStr, createBigRocStr(func.name, writer.roc_ops));
    writer.writeField(value_base, elem_layout, "FunctionInfo", "type_str", RocStr, createBigRocStr(func.type_str, writer.roc_ops));
}

fn writeHostedFunctionInfo(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    elem_layout: layout.Idx,
    hosted: CollectedModuleTypeInfo.CollectedHostedFunctionInfo,
) void {
    writer.zeroValue(value_base, elem_layout);

    const arg_fields_slot = writer.recordField(value_base, elem_layout, "HostedFunctionInfo", "arg_fields");
    const arg_type_ids_slot = writer.recordField(value_base, elem_layout, "HostedFunctionInfo", "arg_type_ids");
    const ret_fields_slot = writer.recordField(value_base, elem_layout, "HostedFunctionInfo", "ret_fields");

    writer.writeField(value_base, elem_layout, "HostedFunctionInfo", "arg_fields", RocList, buildRocList(writer, hosted.arg_fields, arg_fields_slot.layout_idx, writeRecordFieldInfo));
    writer.writeField(value_base, elem_layout, "HostedFunctionInfo", "arg_type_ids", RocList, buildU64RocList(writer, hosted.arg_type_ids, arg_type_ids_slot.layout_idx));
    writer.writeField(value_base, elem_layout, "HostedFunctionInfo", "ffi_symbol", RocStr, createBigRocStr(hosted.ffi_symbol, writer.roc_ops));
    writer.writeField(value_base, elem_layout, "HostedFunctionInfo", "index", u64, hosted.index);
    writer.writeField(value_base, elem_layout, "HostedFunctionInfo", "name", RocStr, createBigRocStr(hosted.name, writer.roc_ops));
    writer.writeField(value_base, elem_layout, "HostedFunctionInfo", "ret_fields", RocList, buildRocList(writer, hosted.ret_fields, ret_fields_slot.layout_idx, writeRecordFieldInfo));
    writer.writeField(value_base, elem_layout, "HostedFunctionInfo", "ret_type_id", u64, hosted.ret_type_id);
    writer.writeField(value_base, elem_layout, "HostedFunctionInfo", "type_str", RocStr, createBigRocStr(hosted.type_str, writer.roc_ops));
}

fn writeModuleTypeInfo(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    elem_layout: layout.Idx,
    module: CollectedModuleTypeInfo,
) void {
    writer.zeroValue(value_base, elem_layout);

    const functions_slot = writer.recordField(value_base, elem_layout, "ModuleTypeInfo", "functions");
    const hosted_functions_slot = writer.recordField(value_base, elem_layout, "ModuleTypeInfo", "hosted_functions");

    writer.writeField(value_base, elem_layout, "ModuleTypeInfo", "functions", RocList, buildRocList(writer, module.functions.items, functions_slot.layout_idx, writeFunctionInfo));
    writer.writeField(value_base, elem_layout, "ModuleTypeInfo", "hosted_functions", RocList, buildRocList(writer, module.hosted_functions.items, hosted_functions_slot.layout_idx, writeHostedFunctionInfo));
    writer.writeField(value_base, elem_layout, "ModuleTypeInfo", "main_type", RocStr, createBigRocStr(module.main_type, writer.roc_ops));
    writer.writeField(value_base, elem_layout, "ModuleTypeInfo", "name", RocStr, createBigRocStr(module.name, writer.roc_ops));
}

fn writeProvidesEntry(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    elem_layout: layout.Idx,
    entry: CollectedProvidesEntry,
) void {
    writer.zeroValue(value_base, elem_layout);
    const exported_slot = writer.recordField(value_base, elem_layout, "ProvidesEntry", "exported");
    writeProvidedExport(writer, exported_slot.ptr, exported_slot.layout_idx, entry.exported);
    writer.writeField(value_base, elem_layout, "ProvidesEntry", "ffi_symbol", RocStr, createBigRocStr(entry.ffi_symbol, writer.roc_ops));
    writer.writeField(value_base, elem_layout, "ProvidesEntry", "name", RocStr, createBigRocStr(entry.name, writer.roc_ops));
}

fn writeProvidedExport(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    provided_export_layout: layout.Idx,
    exported: CollectedProvidedExport,
) void {
    switch (exported) {
        .procedure => |signature| {
            const tag_index = writer.tagIndex("ProvidedExport", "ProvidedProcedure");
            const payload_layout = writer.variantPayloadLayout(provided_export_layout, tag_index);
            writeFunctionSignature(writer, value_base, payload_layout, signature);
            writer.writeTagDiscriminant(value_base, provided_export_layout, tag_index);
        },
        .data => |type_id| {
            const tag_index = writer.tagIndex("ProvidedExport", "ProvidedData");
            _ = writer.variantPayloadLayout(provided_export_layout, tag_index);
            writer.writeValue(value_base, u64, type_id);
            writer.writeTagDiscriminant(value_base, provided_export_layout, tag_index);
        },
    }
}

/// Write a `CallableSignature` value: `Known` with the signature, or `Opaque`.
/// The value's bytes are already zeroed by the caller.
fn writeCallableSignature(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    callable_signature_layout: layout.Idx,
    signature: ?CollectedFunctionSignature,
) void {
    if (signature) |known| {
        const tag_index = writer.tagIndex("CallableSignature", "Known");
        const payload_layout = writer.variantPayloadLayout(callable_signature_layout, tag_index);
        writeFunctionSignature(writer, value_base, payload_layout, known);
        writer.writeTagDiscriminant(value_base, callable_signature_layout, tag_index);
    } else {
        writer.writeTagDiscriminant(value_base, callable_signature_layout, writer.tagIndex("CallableSignature", "Opaque"));
    }
}

fn writeFunctionSignature(
    writer: *const GlueRocValueWriter,
    value_base: [*]u8,
    function_signature_layout: layout.Idx,
    signature: CollectedFunctionSignature,
) void {
    const args_slot = writer.recordField(value_base, function_signature_layout, "FunctionSignature", "args");
    writer.writeField(value_base, function_signature_layout, "FunctionSignature", "args", RocList, buildU64RocList(writer, signature.arg_ids, args_slot.layout_idx));
    writer.writeField(value_base, function_signature_layout, "FunctionSignature", "ret", u64, signature.ret_id);
}

/// Construct the List(Types) Roc value from collected module type info.
fn constructTypesRocList(
    writer: *const GlueRocValueWriter,
    collected_modules: []const CollectedModuleTypeInfo,
    provides_entries: []const CollectedProvidesEntry,
    type_table: *const TypeTable,
    list_layout: layout.Idx,
) RocList {
    const allocated = writer.allocateList(list_layout, 1, true);
    const bytes = allocated.bytes orelse glueInvariant("List(Types) layout unexpectedly had no element bytes", .{});
    const types_base = bytes;
    writer.zeroValue(types_base, allocated.elem_layout);

    const modules_slot = writer.recordField(types_base, allocated.elem_layout, "Types", "modules");
    const provides_slot = writer.recordField(types_base, allocated.elem_layout, "Types", "provides_entries");
    const types_slot = writer.recordField(types_base, allocated.elem_layout, "Types", "types");

    writer.writeField(types_base, allocated.elem_layout, "Types", "modules", RocList, buildRocList(writer, collected_modules, modules_slot.layout_idx, writeModuleTypeInfo));
    writer.writeField(types_base, allocated.elem_layout, "Types", "provides_entries", RocList, buildRocList(writer, provides_entries, provides_slot.layout_idx, writeProvidesEntry));
    writer.writeField(types_base, allocated.elem_layout, "Types", "types", RocList, buildRocList(writer, type_table.entries.items, types_slot.layout_idx, writeTypeInfo));

    return allocated.list;
}

/// Extract files from a Try(List(File), Str) result buffer.
/// Returns the file list on Ok, or an error message on Err.
const GlueResultFile = struct {
    name: []const u8,
    content: []const u8,
};

const GlueResultFiles = struct {
    allocator: Allocator,
    files: []const GlueResultFile,
    err_msg: ?[]const u8,

    fn deinit(self: GlueResultFiles) void {
        for (self.files) |file| {
            self.allocator.free(file.name);
            self.allocator.free(file.content);
        }
        if (self.files.len > 0) self.allocator.free(self.files);
        if (self.err_msg) |err_msg| self.allocator.free(err_msg);
    }
};

fn copyRocStrSlice(allocator: Allocator, str: RocStr) Allocator.Error![]const u8 {
    return try allocator.dupe(u8, str.asSlice());
}

fn extractGlueResult(
    allocator: Allocator,
    writer: *const GlueRocValueWriter,
    result_base: [*]const u8,
    result_layout: layout.Idx,
) Allocator.Error!GlueResultFiles {
    const ok_index = writer.tagIndex("Builtin.Try", "Ok");
    const err_index = writer.tagIndex("Builtin.Try", "Err");
    const discriminant = writer.readTagDiscriminant(result_base, result_layout);

    if (discriminant == ok_index) {
        const files_list_layout = writer.variantPayloadLayout(result_layout, ok_index);
        const files = writer.readValue(result_base, RocList);
        if (files.len() == 0 or files.bytes == null) {
            return .{ .allocator = allocator, .files = &.{}, .err_msg = null };
        }

        const file_layout = writer.listElementLayout(files_list_layout);
        const file_size = writer.sizeOf(file_layout);
        const out = try allocator.alloc(GlueResultFile, files.len());
        errdefer allocator.free(out);
        var initialized: usize = 0;
        errdefer for (out[0..initialized]) |file| {
            allocator.free(file.name);
            allocator.free(file.content);
        };
        const file_bytes = files.bytes.?;
        for (out, 0..) |*file, index| {
            const file_base = file_bytes + index * file_size;
            const name_slot = writer.recordField(file_base, file_layout, "File", "name");
            const content_slot = writer.recordField(file_base, file_layout, "File", "content");
            const name = writer.readValue(name_slot.ptr, RocStr);
            const content = writer.readValue(content_slot.ptr, RocStr);
            const owned_name = try copyRocStrSlice(allocator, name);
            errdefer allocator.free(owned_name);
            file.* = .{
                .name = owned_name,
                .content = try copyRocStrSlice(allocator, content),
            };
            initialized += 1;
        }
        return .{ .allocator = allocator, .files = out, .err_msg = null };
    }

    if (discriminant == err_index) {
        _ = writer.variantPayloadLayout(result_layout, err_index);
        const err = writer.readValue(result_base, RocStr);
        return .{ .allocator = allocator, .files = &.{}, .err_msg = try copyRocStrSlice(allocator, err) };
    }

    glueInvariant("glue result Try discriminant {d} was neither Ok nor Err", .{discriminant});
}

fn testExtractOwnedGlueFiles(output_allocator: Allocator) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const expected_name = "generated_file_with_a_long_name.txt";
    const expected_content = "runtime-allocated content longer than an inline Roc string";
    const result = extracted: {
        var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
        defer arena.deinit();
        const allocator = arena.allocator();
        var layouts = try layout.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        var schemas = lir.CheckedPipeline.RuntimeValueSchemaStore.init(allocator);
        // The test's schema text is borrowed; the arena owns the table storage.
        try schemas.records.append(allocator, .{ .type_name = "File", .fields = &.{
            .{ .name = "name", .logical_index = 0 },
            .{ .name = "content", .logical_index = 1 },
        } });
        try schemas.tag_unions.append(allocator, .{ .type_name = "Builtin.Try", .tags = &.{
            .{ .name = "Err", .discriminant = 0 },
            .{ .name = "Ok", .discriminant = 1 },
        } });
        var runtime = eval_mod.RuntimeHostEnv.init(std.testing.allocator);
        defer runtime.deinit();
        const writer = GlueRocValueWriter{ .layouts = &layouts, .schemas = &schemas, .roc_ops = runtime.get_ops() };
        const file_layout = try layouts.putStructFields(&.{ .{ .index = 0, .layout = .str }, .{ .index = 1, .layout = .str } });
        const list_layout = try layouts.insertList(file_layout);
        const result_layout = try layouts.putTagUnion(&.{ .str, list_layout });
        const files = writer.allocateList(list_layout, 2, true);
        for (0..2) |index| {
            const file = files.bytes.? + index * files.elem_size;
            writer.writeField(file, file_layout, "File", "name", RocStr, RocStr.fromSlice(expected_name, runtime.get_ops()));
            writer.writeField(file, file_layout, "File", "content", RocStr, RocStr.fromSlice(expected_content, runtime.get_ops()));
        }
        const result_buf = try allocator.alloc(u8, writer.sizeOf(result_layout));
        writer.zeroValue(result_buf.ptr, result_layout);
        writer.writeValue(result_buf.ptr, RocList, files.list);
        writer.writeTagDiscriminant(result_buf.ptr, result_layout, 1);
        break :extracted try extractGlueResult(output_allocator, &writer, result_buf.ptr, result_layout);
    };
    defer result.deinit();
    // The source list and strings are gone; only independent copies can work.
    try std.testing.expectEqual(@as(usize, 2), result.files.len);
    for (result.files) |file| {
        try std.testing.expectEqualStrings(expected_name, file.name);
        try std.testing.expectEqualStrings(expected_content, file.content);
    }
}

test "glue result extraction owns files and cleans up every allocation failure" {
    try std.testing.checkAllAllocationFailures(std.testing.allocator, testExtractOwnedGlueFiles, .{});
}

fn typeTableKeysEqual(a: []const TypeTableKey, b: []const TypeTableKey) bool {
    if (a.len != b.len) return false;
    for (a, b) |x, y| {
        if (!checkedArtifactKeysEqual(x.artifact_key, y.artifact_key)) return false;
        if (x.checked_type != y.checked_type) return false;
    }
    return true;
}

fn checkedTypePayload(
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    checked_type: CheckedArtifact.CheckedTypeId,
) CheckedArtifact.CheckedTypePayload {
    return artifact.checked_types.payload(checked_type);
}

fn checkedTypeRootForScheme(
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    scheme: CheckedArtifact.CheckedTypeSchemeId,
) CheckedArtifact.CheckedTypeId {
    return artifact.checked_types.scheme(scheme).root;
}

fn appendRecordRowFields(
    gpa: std.mem.Allocator,
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    head: CheckedArtifact.CheckedRecordFields,
    ext: CheckedArtifact.CheckedTypeId,
    fields: *std.ArrayList(CheckedArtifact.CheckedRecordField),
) Allocator.Error!void {
    try head.appendTo(gpa, fields);

    var current: ?CheckedArtifact.CheckedTypeId = ext;
    var seen = collections.DenseMap(CheckedArtifact.CheckedTypeId, void).init(gpa);
    defer seen.deinit();

    while (current) |current_id| {
        if (seen.contains(current_id)) break;
        try seen.put(current_id, {});

        switch (checkedTypePayload(artifact, current_id)) {
            .alias => |alias| current = alias.backing,
            .empty_record => break,
            .flex, .rigid => |variable| {
                if (variable.row_default == .empty_record) break;
                glueInvariant("open non-record checked row reached glue record conversion", .{});
            },
            .record => |record| {
                try record.fields.appendTo(gpa, fields);
                current = record.ext;
            },
            .pending, .field_kind, .err, .tuple, .nominal, .function, .tag_union, .empty_tag_union => glueInvariant("non-record checked row reached glue record conversion", .{}),
        }
    }
}

fn sortRecordFieldsByName(
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    fields: []CheckedArtifact.CheckedRecordField,
) void {
    std.mem.sort(CheckedArtifact.CheckedRecordField, fields, &artifact.canonical_names, checkedRecordFieldLessThan);
}

fn checkedRecordFieldLessThan(
    names: *const CanonicalNameStore,
    lhs: CheckedArtifact.CheckedRecordField,
    rhs: CheckedArtifact.CheckedRecordField,
) bool {
    return names.recordFieldLabelTextLessThan(lhs.name, rhs.name);
}

fn appendTagRowTags(
    gpa: std.mem.Allocator,
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    head: CheckedArtifact.CheckedTags,
    ext: ?CheckedArtifact.CheckedTypeId,
    tags: *std.ArrayList(CheckedArtifact.CheckedTag),
) Allocator.Error!void {
    try head.appendTo(gpa, tags);

    var current = ext;
    var seen = collections.DenseMap(CheckedArtifact.CheckedTypeId, void).init(gpa);
    defer seen.deinit();

    while (current) |current_id| {
        if (seen.contains(current_id)) break;
        try seen.put(current_id, {});

        switch (checkedTypePayload(artifact, current_id)) {
            .alias => |alias| current = alias.backing,
            .empty_tag_union => break,
            .flex, .rigid => |variable| {
                if (variable.row_default == .empty_tag_union) break;
                glueInvariant("open non-tag checked row reached glue tag-union conversion", .{});
            },
            .tag_union => |tag_union| {
                try tag_union.tags.appendTo(gpa, tags);
                current = tag_union.ext;
            },
            .pending, .field_kind, .err, .record, .tuple, .nominal, .function, .empty_record => glueInvariant("non-tag checked row reached glue tag-union conversion", .{}),
        }
    }
}

fn typeStringAlloc(
    gpa: std.mem.Allocator,
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    checked_type: CheckedArtifact.CheckedTypeId,
) Allocator.Error![]const u8 {
    var buf = std.ArrayList(u8).empty;
    errdefer buf.deinit(gpa);
    var active = collections.DenseMap(CheckedArtifact.CheckedTypeId, void).init(gpa);
    defer active.deinit();
    try writeTypeString(gpa, artifact, checked_type, &buf, &active);
    return buf.toOwnedSlice(gpa);
}

fn writeTypeString(
    gpa: std.mem.Allocator,
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    checked_type: CheckedArtifact.CheckedTypeId,
    buf: *std.ArrayList(u8),
    active: *collections.DenseMap(CheckedArtifact.CheckedTypeId, void),
) Allocator.Error!void {
    if (active.contains(checked_type)) {
        try buf.appendSlice(gpa, "<cycle>");
        return;
    }
    try active.put(checked_type, {});
    defer _ = active.remove(checked_type);

    switch (checkedTypePayload(artifact, checked_type)) {
        .pending => glueInvariant("pending checked type reached glue type string", .{}),
        .field_kind, .err => glueInvariant("erroneous checked type reached glue type string", .{}),
        .flex => try buf.appendSlice(gpa, "flex"),
        .rigid => try buf.appendSlice(gpa, "rigid"),
        .alias => |alias| try writeTypeString(gpa, artifact, alias.backing, buf, active),
        .record => |record| try writeRecordTypeString(gpa, artifact, record.fields, record.ext, buf, active),
        .tuple => |items| try writeTupleTypeString(gpa, artifact, items, buf, active),
        .nominal => |nominal| try writeNominalTypeString(gpa, artifact, nominal, buf, active),
        .function => |func| try writeFunctionTypeString(gpa, artifact, func, buf, active),
        .empty_record => try buf.appendSlice(gpa, "{}"),
        .tag_union => |tag_union| try writeTagUnionTypeString(gpa, artifact, tag_union.tags, tag_union.ext, buf, active),
        .empty_tag_union => try buf.appendSlice(gpa, "[]"),
    }
}

fn writeNominalTypeString(
    gpa: std.mem.Allocator,
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    nominal: CheckedArtifact.CheckedNominalType,
    buf: *std.ArrayList(u8),
    active: *collections.DenseMap(CheckedArtifact.CheckedTypeId, void),
) Allocator.Error!void {
    const name = TypeTable.getTypeDisplayName(artifact.canonical_names.typeNameText(nominal.name));
    try buf.appendSlice(gpa, name);
    const args = artifact.checked_types.nominalDeclaredArgs(nominal);
    if (args.len == 0) return;
    try buf.append(gpa, '(');
    for (args, 0..) |arg, i| {
        if (i > 0) try buf.appendSlice(gpa, ", ");
        try writeTypeString(gpa, artifact, arg, buf, active);
    }
    try buf.append(gpa, ')');
}

fn writeFunctionTypeString(
    gpa: std.mem.Allocator,
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    func: CheckedArtifact.CheckedFunctionType,
    buf: *std.ArrayList(u8),
    active: *collections.DenseMap(CheckedArtifact.CheckedTypeId, void),
) Allocator.Error!void {
    if (func.args.len == 0) {
        try buf.appendSlice(gpa, "{}");
    } else {
        for (func.args, 0..) |arg, i| {
            if (i > 0) try buf.appendSlice(gpa, ", ");
            try writeTypeString(gpa, artifact, arg, buf, active);
        }
    }
    try buf.appendSlice(gpa, if (func.kind == .effectful) " => " else " -> ");
    try writeTypeString(gpa, artifact, func.ret, buf, active);
}

fn writeRecordTypeString(
    gpa: std.mem.Allocator,
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    fields: CheckedArtifact.CheckedRecordFields,
    ext: CheckedArtifact.CheckedTypeId,
    buf: *std.ArrayList(u8),
    active: *collections.DenseMap(CheckedArtifact.CheckedTypeId, void),
) Allocator.Error!void {
    var all_fields = std.ArrayList(CheckedArtifact.CheckedRecordField).empty;
    defer all_fields.deinit(gpa);
    try appendRecordRowFields(gpa, artifact, fields, ext, &all_fields);

    if (all_fields.items.len == 0) {
        try buf.appendSlice(gpa, "{}");
        return;
    }

    var indices = try gpa.alloc(usize, all_fields.items.len);
    defer gpa.free(indices);
    for (0..all_fields.items.len) |i| indices[i] = i;
    const SortCtx = struct {
        fields: []const CheckedArtifact.CheckedRecordField,
        names: *const CanonicalNameStore,

        pub fn lessThan(ctx: @This(), a: usize, b: usize) bool {
            return std.mem.lessThan(
                u8,
                ctx.names.recordFieldLabelText(ctx.fields[a].name),
                ctx.names.recordFieldLabelText(ctx.fields[b].name),
            );
        }
    };
    std.mem.sort(usize, indices, SortCtx{ .fields = all_fields.items, .names = &artifact.canonical_names }, SortCtx.lessThan);

    try buf.appendSlice(gpa, "{ ");
    for (indices, 0..) |src_idx, i| {
        if (i > 0) try buf.appendSlice(gpa, ", ");
        const field = all_fields.items[src_idx];
        try buf.appendSlice(gpa, artifact.canonical_names.recordFieldLabelText(field.name));
        // An optional field renders its kind (`name ?: T`), mirroring the
        // solver-side TypeWriter (design.md "Field Kinds").
        try buf.appendSlice(gpa, if (field.kind.tag == .optional) " ?: " else " : ");
        try writeTypeString(gpa, artifact, field.ty, buf, active);
    }
    try buf.appendSlice(gpa, " }");
}

fn writeTupleTypeString(
    gpa: std.mem.Allocator,
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    items: []const CheckedArtifact.CheckedTypeId,
    buf: *std.ArrayList(u8),
    active: *collections.DenseMap(CheckedArtifact.CheckedTypeId, void),
) Allocator.Error!void {
    try buf.append(gpa, '(');
    for (items, 0..) |item, i| {
        if (i > 0) try buf.appendSlice(gpa, ", ");
        try writeTypeString(gpa, artifact, item, buf, active);
    }
    try buf.append(gpa, ')');
}

fn writeTagUnionTypeString(
    gpa: std.mem.Allocator,
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    tags: CheckedArtifact.CheckedTags,
    ext: CheckedArtifact.CheckedTypeId,
    buf: *std.ArrayList(u8),
    active: *collections.DenseMap(CheckedArtifact.CheckedTypeId, void),
) Allocator.Error!void {
    var all_tags = std.ArrayList(CheckedArtifact.CheckedTag).empty;
    defer all_tags.deinit(gpa);
    try appendTagRowTags(gpa, artifact, tags, ext, &all_tags);

    try buf.append(gpa, '[');
    for (all_tags.items, 0..) |tag, i| {
        if (i > 0) try buf.appendSlice(gpa, ", ");
        try buf.appendSlice(gpa, artifact.canonical_names.tagLabelText(tag.name));
        const tag_args = tag.args;
        if (tag_args.len > 0) {
            try buf.append(gpa, '(');
            for (tag_args, 0..) |arg, arg_i| {
                if (arg_i > 0) try buf.appendSlice(gpa, ", ");
                try writeTypeString(gpa, artifact, arg, buf, active);
            }
            try buf.append(gpa, ')');
        }
    }
    try buf.append(gpa, ']');
}

/// Collect type information from a published checked artifact.
fn collectModuleTypeInfo(
    gpa: Allocator,
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    module_name: []const u8,
    hosted_indices: []const HostedProcGlobalIndex,
    type_table: *TypeTable,
) TypeTableError!?CollectedModuleTypeInfo {
    var main_type_str: []const u8 = try gpa.dupe(u8, "");
    errdefer gpa.free(main_type_str);
    for (artifact.checked_types.nominal_declarations.items()) |declaration| {
        const type_name = TypeTable.getTypeDisplayName(artifact.canonical_names.typeNameText(artifact.checked_types.nominalDeclarationName(declaration)));
        if (std.mem.eql(u8, type_name, module_name)) {
            gpa.free(main_type_str);
            main_type_str = try typeStringAlloc(gpa, artifact, declaration.declaration_root);
            break;
        }
    }

    // Collect functions
    var functions = std.ArrayList(CollectedModuleTypeInfo.CollectedFunctionInfo).empty;
    errdefer {
        for (functions.items) |f| {
            gpa.free(f.name);
            gpa.free(f.type_str);
        }
        functions.deinit(gpa);
    }
    var hosted_functions = std.ArrayList(CollectedModuleTypeInfo.CollectedHostedFunctionInfo).empty;
    errdefer {
        for (hosted_functions.items) |h| {
            gpa.free(h.ffi_symbol);
            gpa.free(h.name);
            gpa.free(h.type_str);
            for (h.arg_fields) |field| {
                gpa.free(field.name);
                gpa.free(field.type_str);
            }
            gpa.free(h.arg_fields);
            for (h.ret_fields) |field| {
                gpa.free(field.name);
                gpa.free(field.type_str);
            }
            gpa.free(h.ret_fields);
            if (h.arg_type_ids.len > 0) gpa.free(h.arg_type_ids);
        }
        hosted_functions.deinit(gpa);
    }

    // Membership and local names come from the module's structured method
    // tables (owner declaration + bare member ident), not from re-parsing
    // qualified export-name strings.
    const module_env = artifact.moduleEnvConst();
    var member_by_def = std.AutoHashMap(can.CIR.Def.Idx, can.ModuleEnv.MethodKey).init(gpa);
    defer member_by_def.deinit();
    for (module_env.method_defs.entries.items()) |member_entry| {
        try member_by_def.put(member_entry.value.def_idx, member_entry.key);
    }

    for (artifact.top_level_values.entries.items()) |entry| {
        const def_idx = entry.def;

        // A platform module's own hosted declaration is a plain top-level
        // value rather than a member of an exposed type module, so it reaches
        // the host boundary here without a member entry.
        const is_member = member_by_def.get(def_idx) != null;
        const hosted_proc_for_entry = hostedProcForDef(&artifact.hosted_procs, def_idx);
        if (!is_member and hosted_proc_for_entry == null) continue;
        const source_name = artifact.canonical_names.exportNameText(entry.source_name);
        const local_name = if (is_member)
            try moduleLocalMemberName(gpa, module_name, source_name)
        else
            try gpa.dupe(u8, source_name);
        defer gpa.free(local_name);

        const checked_type = checkedTypeRootForScheme(artifact, entry.source_scheme);
        const type_str = try typeStringAlloc(gpa, artifact, checked_type);
        errdefer gpa.free(type_str);

        if (hosted_proc_for_entry) |hosted_proc| {
            type_table.boundary_value_name = local_name;
            defer type_table.boundary_value_name = null;
            const metadata = try type_table.collectHostedFunctionMetadata(artifact, checked_type);
            errdefer {
                type_table.freeRecordFieldInfo(metadata.arg_fields);
                type_table.freeRecordFieldInfo(metadata.ret_fields);
                gpa.free(metadata.arg_type_ids);
            }

            const bound = hostedBindingForDef(hosted_indices, artifact.key, def_idx) orelse
                glueInvariant("hosted function '{s}' has no platform hosted symbol", .{hosted_proc.orderKey(&artifact.hosted_procs)});
            const hosted_symbol = bound.symbol;
            const ffi_symbol = try gpa.dupe(u8, hosted_symbol);
            errdefer gpa.free(ffi_symbol);
            const name = try gpa.dupe(u8, local_name);
            errdefer gpa.free(name);
            try hosted_functions.append(gpa, .{
                .index = bound.index,
                .ffi_symbol = ffi_symbol,
                .name = name,
                .type_str = type_str,
                .arg_fields = metadata.arg_fields,
                .ret_fields = metadata.ret_fields,
                .arg_type_ids = metadata.arg_type_ids,
                .ret_type_id = metadata.ret_type_id,
            });
        } else switch (entry.value) {
            .procedure_binding => {
                const name = try gpa.dupe(u8, local_name);
                errdefer gpa.free(name);
                try functions.append(gpa, .{
                    .name = name,
                    .type_str = type_str,
                });
            },
            .const_ref => gpa.free(type_str),
        }
    }

    return CollectedModuleTypeInfo{
        .name = try gpa.dupe(u8, module_name),
        .main_type = main_type_str,
        .functions = functions,
        .hosted_functions = hosted_functions,
    };
}

fn moduleLocalMemberName(
    allocator: Allocator,
    module_name: []const u8,
    source_name: []const u8,
) Allocator.Error![]const u8 {
    if (module_name.len == 0) return try allocator.dupe(u8, source_name);
    if (!std.mem.startsWith(u8, source_name, module_name)) return try allocator.dupe(u8, source_name);
    if (source_name.len == module_name.len) return try allocator.dupe(u8, source_name);
    if (source_name[module_name.len] != '.') return try allocator.dupe(u8, source_name);
    return try allocator.dupe(u8, source_name[module_name.len + 1 ..]);
}

test "issue 12760: boundary layout requirements survive memoization and callable speculation" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "main.roc", .data =
        \\platform "boundary-layout"
        \\    requires { [Model : model] for program : { render : model -> Str } }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_probe": probe }
        \\    targets: {}
        \\
        \\Alias(a) :: a
        \\Wrapper(a) := a
        \\probe : Model, Alias(Model), Wrapper(Model), { value : Model, tag : I32 }, Box(Model), Box((Model -> Model)), Box((U64 -> U64)), Box({ value : Model, tag : I32 }) -> Model
        \\probe = |model, _, _, _, _, _, _, _| model
    });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "main.roc", gpa);
    defer gpa.free(path);
    var env = try BuildEnv.init(gpa, .single_threaded, 1, RocTarget.detectNative(), cwd, io, .lss);
    defer env.deinit();
    try env.build(path);
    var diagnostics = std.Io.Writer.Allocating.init(gpa);
    defer diagnostics.deinit();
    const counts = try env.renderDiagnostics(&diagnostics.writer, reporting.ReportingConfig.initMarkdown());
    if (counts.errors != 0) std.debug.print("{s}", .{diagnostics.written()});
    try std.testing.expectEqual(@as(u32, 0), counts.errors);
    const modules = try env.getModulesInSerializationOrder(gpa);
    defer gpa.free(modules);
    var artifacts = ArtifactKeyMap.init(gpa);
    defer artifacts.deinit();
    var platform: ?*const CheckedArtifact.CheckedModuleArtifact = null;
    for (modules) |mod| {
        const artifact = mod.semantic.checked_artifact orelse continue;
        try artifacts.put(artifact.key.digest(), artifact);
        if (mod.is_platform_main) platform = artifact;
    }
    const artifact = platform orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(@as(usize, 1), artifact.provided_exports.exports.items().len);
    const procedure = artifact.provided_exports.exports.items()[0].procedure;
    const signature = CheckedArtifact.checkedFunctionPayload(&artifact.checked_types, procedure.checked_type, "test provided procedure");
    try std.testing.expectEqual(@as(usize, 8), signature.args.len);

    // Signature conversion visits the result first. Both kinds of procedure
    // boundary reject an unresolved result, before registering any arguments.
    for ([_]bool{ false, true }) |hosted| {
        var result_table = TypeTable.init(gpa, &artifacts);
        defer result_table.deinit();
        result_table.boundary_value_name = "probe";
        if (hosted) {
            try std.testing.expectError(error.UnresolvedByValue, result_table.collectHostedFunctionMetadata(artifact, procedure.checked_type));
        } else {
            try std.testing.expectError(error.UnresolvedByValue, result_table.providedProcedureSignature(artifact, procedure.checked_type));
        }
        try std.testing.expectEqual(@as(usize, 0), result_table.roots.count());
        try std.testing.expect(std.mem.find(u8, result_table.unresolved_error.?, "probe") != null);
    }

    // Exercise bare variables, aliases, nominal backings and an aggregate
    // holding the variable by value in both memo tables, with either the
    // opaque use or the rejected value use first.
    for (signature.args[0..4]) |ty| {
        for ([_]u32{ 0, 1 }) |open_ctx| {
            for ([_]bool{ false, true }) |opaque_first| {
                var table = TypeTable.init(gpa, &artifacts);
                defer table.deinit();
                table.open_ctx = open_ctx;
                table.next_open_ctx = open_ctx;
                table.boundary_value_name = "probe";
                const first = if (opaque_first) try table.getOrInsert(artifact, ty, .heap_indirect) else null;
                const mark = table.beginSpeculation();
                try std.testing.expectError(error.UnresolvedByValue, table.getOrInsertRoot(artifact, ty));
                try std.testing.expect(table.unresolved_error != null);
                try std.testing.expect(std.mem.find(u8, table.unresolved_error.?, "probe") != null);
                table.rollbackSpeculation(mark);
                table.endSpeculation();
                try std.testing.expectEqual(@as(usize, 0), table.roots.count());
                const indirect = try table.getOrInsert(artifact, ty, .heap_indirect);
                if (first) |existing| try std.testing.expectEqual(existing, indirect);
                try std.testing.expect(table.entries.items[@intCast(indirect)].repr == .unknown);
                const entry_count = table.entries.items.len;
                try std.testing.expectEqual(indirect, try table.getOrInsert(artifact, ty, .heap_indirect));
                try std.testing.expectEqual(entry_count, table.entries.items.len);
                // Reusing a nominal's unknown entry by value must fail even
                // inside a composite, not just at getOrInsertRoot.
                try std.testing.expectError(error.UnresolvedByValue, table.getOrInsert(artifact, ty, .by_value));
                try std.testing.expectEqual(entry_count, table.entries.items.len);
            }
        }
    }

    var table = TypeTable.init(gpa, &artifacts);
    defer table.deinit();
    // The same unknown type can still be carried behind a real box. A
    // directly boxed callable stays representable, but a callable over the
    // unknown type must not advertise a fabricated ABI.
    const boxed = try table.getOrInsertRoot(artifact, signature.args[4]);
    try std.testing.expect(table.entries.items[@intCast(boxed)].repr == .box);
    const before_callable = table.entries.items.len;
    const opaque_box = try table.getOrInsertRoot(artifact, signature.args[5]);
    const opaque_callable = table.entries.items[@intCast(opaque_box)].repr.box.inner_id;
    try std.testing.expect(table.entries.items[@intCast(opaque_callable)].repr.erased_callable.signature == null);
    try std.testing.expect(table.unresolved_error == null);
    try std.testing.expectEqual(before_callable + 2, table.entries.items.len);
    const concrete_box = try table.getOrInsertRoot(artifact, signature.args[6]);
    const concrete_callable = table.entries.items[@intCast(concrete_box)].repr.box.inner_id;
    try std.testing.expect(table.entries.items[@intCast(concrete_callable)].repr.erased_callable.signature != null);
    try std.testing.expect(table.unresolved_error == null);
    try std.testing.expectEqual(boxed, try table.getOrInsertRoot(artifact, signature.args[4]));

    // A box over an aggregate holding the unknown type by value is a box over
    // one opaque target. Nothing of the aggregate's partial description (its
    // `tag` field) stays in the table.
    const before_record_box = table.entries.items.len;
    const record_box = try table.getOrInsertRoot(artifact, signature.args[7]);
    const record_payload = table.entries.items[@intCast(record_box)].repr.box.inner_id;
    try std.testing.expect(table.entries.items[@intCast(record_payload)].repr == .unknown);
    try std.testing.expect(table.unresolved_error == null);
    try std.testing.expectEqual(before_record_box + 2, table.entries.items.len);

    // Checking's defaults still commit a standalone representation.
    try std.testing.expect((try TypeTable.convertTypeVariable(.{ .row_default = .empty_record })) == .unit);
    try std.testing.expect((try TypeTable.convertTypeVariable(.{ .row_default = .empty_tag_union })) == .unit);
    try std.testing.expect((try TypeTable.convertTypeVariable(.{ .numeric_default_phase = .mono_specialization })) == .dec);
    try std.testing.expectError(error.UnresolvedByValue, TypeTable.convertTypeVariable(.{}));
}

// A dev glue plugin is LLVM code at O0, where nothing inlines the builtins'
// call into the UTF-8 validation payload linked for this machine's CPU, so
// the call's result crosses the ABI between the wasm-compiled builtins and the
// natively compiled payload.
test "Str.from_utf8 in a dev glue plugin accepts well-formed text and rejects ill-formed text" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "main.roc", .data =
        \\platform "utf8-probe"
        \\    requires {} { main : U64 -> U64 }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_probe": probe }
        \\    targets: {}
        \\
        \\probe : U64 -> U64
        \\probe = |n| main(n)
    });
    // Every input is built from the type list the plugin receives, so the
    // validation runs in the plugin rather than at compile time. The lengths
    // put the end of the ASCII prefix before, at and after each 16- and
    // 32-byte block boundary.
    try tmp.dir.writeFile(io, .{ .sub_path = "Spec.roc", .data =
        \\app [make_glue] { pf: platform glue }
        \\
        \\import pf.Types
        \\import pf.File
        \\
        \\check : List(U8) -> Str
        \\check = |bytes| match Str.from_utf8(bytes) {
        \\    Ok(_) => "ok"
        \\    Err(_) => "err"
        \\}
        \\
        \\make_glue : List(Types) -> Try(List(File), Str)
        \\make_glue = |types_list| {
        \\    zero = types_list.len() - types_list.len()
        \\    var $out = ""
        \\    for len in [0, 1, 15, 16, 17, 31, 32, 33, 64] {
        \\        ascii = List.repeat('a', len + zero)
        \\        multi = ascii.concat(Str.to_utf8("é漢🎉"))
        \\        $out = "${$out}${check(ascii)} ${check(multi)} ${check(ascii.append(0xFF))}\n"
        \\    }
        \\    Ok([{ name: "from_utf8.txt", content: $out }])
        \\}
    });
    const spec_path = try tmp.dir.realPathFileAlloc(io, "Spec.roc", gpa);
    defer gpa.free(spec_path);
    const platform_path = try tmp.dir.realPathFileAlloc(io, "main.roc", gpa);
    defer gpa.free(platform_path);
    const out_dir = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(out_dir);

    var stderr = std.Io.Writer.Allocating.init(gpa);
    defer stderr.deinit();
    var stdout = std.Io.Writer.Allocating.init(gpa);
    defer stdout.deinit();
    rocGlue(gpa, &stderr.writer, &stdout.writer, .{
        .glue_spec = spec_path,
        .output_dir = out_dir,
        .platform_path = platform_path,
        .report_config = reporting.ReportingConfig.initMarkdown(),
        .opt = .dev,
        .host_arch = builtin.target.cpu.arch,
        .host_ptr_bit_width = builtin.target.ptrBitWidth(),
        .no_cache = true,
    }, io) catch |err| {
        std.debug.print("{s}", .{stderr.written()});
        return err;
    };

    const result = try tmp.dir.readFileAlloc(io, "from_utf8.txt", gpa, .limited(4096));
    defer gpa.free(result);
    var expected: [9 * "ok ok err\n".len]u8 = undefined;
    for (0..9) |line| @memcpy(expected[line * "ok ok err\n".len ..][0.."ok ok err\n".len], "ok ok err\n");
    try std.testing.expectEqualStrings(&expected, result);
}

test "glue reports what a spec debugged before it crashed" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const out_dir = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(out_dir);

    var stderr = std.Io.Writer.Allocating.init(gpa);
    defer stderr.deinit();
    var stdout = std.Io.Writer.Allocating.init(gpa);
    defer stdout.deinit();
    try std.testing.expectError(error.CompilationFailed, rocGlue(gpa, &stderr.writer, &stdout.writer, .{
        .glue_spec = "test/glue-spec-errors/crash.roc",
        .output_dir = out_dir,
        .platform_path = "test/fx/platform/main.roc",
        .report_config = reporting.ReportingConfig.initMarkdown(),
        .opt = .dev,
        .host_arch = builtin.target.cpu.arch,
        .host_ptr_bit_width = builtin.target.ptrBitWidth(),
        .no_cache = true,
    }, io));
    try std.testing.expectEqualStrings(
        "[dbg] \"before the crash\"\n" ++
            "Error running glue spec: crashed with message: the spec crashed\n" ++
            "Error: Compilation failed\n",
        stderr.written(),
    );
}

// A `File` names a file to create in the output directory, so a name that
// reaches outside it is refused, and no file of the result is written.
test "glue refuses file names that leave the output directory" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "main.roc", .data =
        \\platform "names-probe"
        \\    requires {} { main : U64 -> U64 }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_probe": probe }
        \\    targets: {}
        \\
        \\probe : U64 -> U64
        \\probe = |n| main(n)
    });
    const platform_path = try tmp.dir.realPathFileAlloc(io, "main.roc", gpa);
    defer gpa.free(platform_path);
    try tmp.dir.createDirPath(io, "out");
    const out_dir = try tmp.dir.realPathFileAlloc(io, "out", gpa);
    defer gpa.free(out_dir);

    for ([_][]const u8{ "../escaped.txt", "sub/../../escaped.txt", "..\\\\escaped.txt" }) |name| {
        var spec_source = std.Io.Writer.Allocating.init(gpa);
        defer spec_source.deinit();
        try spec_source.writer.print(
            \\app [make_glue] {{ pf: platform glue }}
            \\
            \\import pf.Types
            \\import pf.File
            \\
            \\make_glue : List(Types) -> Try(List(File), Str)
            \\make_glue = |_| Ok([{{ name: "kept.txt", content: "kept" }}, {{ name: "{s}", content: "escaped" }}])
        , .{name});
        try tmp.dir.writeFile(io, .{ .sub_path = "Spec.roc", .data = spec_source.written() });
        const spec_path = try tmp.dir.realPathFileAlloc(io, "Spec.roc", gpa);
        defer gpa.free(spec_path);

        var stderr = std.Io.Writer.Allocating.init(gpa);
        defer stderr.deinit();
        var stdout = std.Io.Writer.Allocating.init(gpa);
        defer stdout.deinit();
        try std.testing.expectError(error.CompilationFailed, rocGlue(gpa, &stderr.writer, &stdout.writer, .{
            .glue_spec = spec_path,
            .output_dir = out_dir,
            .platform_path = platform_path,
            .report_config = reporting.ReportingConfig.initMarkdown(),
            .opt = .dev,
            .host_arch = builtin.target.cpu.arch,
            .host_ptr_bit_width = builtin.target.ptrBitWidth(),
            .no_cache = true,
        }, io));

        try std.testing.expectError(error.FileNotFound, tmp.dir.access(io, "escaped.txt", .{}));
        try std.testing.expectError(error.FileNotFound, tmp.dir.access(io, "out/..\\escaped.txt", .{}));
        try std.testing.expectError(error.FileNotFound, tmp.dir.access(io, "out/kept.txt", .{}));
    }
}

test "glue refuses an LLVM plugin for an arm32 host before any work, and not for a 64-bit host or the dev backend" {
    const gpa = std.testing.allocator;
    var stderr = std.Io.Writer.Allocating.init(gpa);
    defer stderr.deinit();
    var stdout = std.Io.Writer.Allocating.init(gpa);
    defer stdout.deinit();

    // Neither file exists, so a refusal shows the host was checked first.
    const refused: GlueArgs = .{
        .glue_spec = "no-such-spec.roc",
        .output_dir = ".",
        .platform_path = "no-such-platform.roc",
        .report_config = reporting.ReportingConfig.initMarkdown(),
        .opt = .speed,
        .host_arch = .arm,
        .host_ptr_bit_width = 32,
    };
    try std.testing.expectError(error.LlvmBackendUnavailable, rocGlue(gpa, &stderr.writer, &stdout.writer, refused, std.testing.io));
    try std.testing.expectEqualStrings("Error: roc glue --opt=speed needs the LLVM backend, which does not support this 32-bit arm host. Leave out --opt to use the dev backend.\n", stderr.written());

    stderr.clearRetainingCapacity();
    try std.testing.expectError(error.LlvmBackendUnavailable, buildGlueSpecPluginFile(gpa, &stderr.writer, "no-such-spec.roc", "plugin.o", .size, .arm, 32, reporting.ReportingConfig.initMarkdown(), std.testing.io));
    try std.testing.expectEqualStrings("Error: Building a glue plugin with --opt=size needs the LLVM backend, which does not support this 32-bit arm host.\n", stderr.written());

    // Past the host check, the missing spec is what fails.
    var on_64_bit_host = refused;
    on_64_bit_host.host_arch = .x86_64;
    on_64_bit_host.host_ptr_bit_width = 64;
    try std.testing.expectError(error.GlueSpecNotFound, rocGlue(gpa, &stderr.writer, &stdout.writer, on_64_bit_host, std.testing.io));
    var with_dev_backend = refused;
    with_dev_backend.opt = .dev;
    try std.testing.expectError(error.GlueSpecNotFound, rocGlue(gpa, &stderr.writer, &stdout.writer, with_dev_backend, std.testing.io));
}

// Lock the schema-directed marshaller against the actual checked glue platform.
// No Zig extern record mirror participates in this boundary.
test "glue platform marshalling schema matches checked Roc records" {
    const gpa = std.testing.allocator;
    var diagnostics = std.Io.Writer.Allocating.init(gpa);
    defer diagnostics.deinit();
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        var spec = compileGlueSpec(gpa, &diagnostics.writer, "src/glue/src/DebugGlue.roc", true, reporting.ReportingConfig.initMarkdown(), strategy, std.testing.io) catch |err| {
            std.debug.print("{s}", .{diagnostics.written()});
            return err;
        };
        defer spec.deinit(gpa);
        try checkGluePlatformMarshallingSchema(spec.boundary());
    }
}

/// The host boundary of `spec`'s `roc_make_glue` entrypoint, which a glue
/// run from unit images marshals under instead of a lowered program's layouts.
fn testEntrypointBoundary(gpa: Allocator, spec: *const CompiledGlueSpec) Allocator.Error!lir.CheckedPipeline.BoxyEntrypointBoundary {
    const request = for (spec.lir_roots) |root| {
        const symbol = spec.root_artifact.providedEntrypointName(root) orelse continue;
        if (std.mem.eql(u8, symbol, builtins.shim_symbols.roc_make_glue)) break root;
    } else unreachable; // compileGlueSpec selected a `roc_make_glue` root from these requests
    return lir.CheckedPipeline.BoxyEntrypointBoundary.init(
        gpa,
        .{ .root = CheckedArtifact.loweringViewWithRelations(spec.root_artifact, spec.relation_artifacts), .imports = spec.imported_artifacts },
        request,
        base.target.TargetUsize.native,
    );
}

fn glueBoundaryOf(boundary: *const lir.CheckedPipeline.BoxyEntrypointBoundary) GlueBoundary {
    return .{
        .layouts = boundary.layouts(),
        .schemas = &boundary.runtime_value_schemas,
        .types_layout = boundary.argLayouts()[0],
        .ret_layout = boundary.retLayout(),
    };
}

// A glue run from unit images, or from an installed plugin, lowers no
// program, so the entrypoint boundary is its only source of layouts. It must
// pass the same lock as the programs both strategies lower, and marshal every
// value of the protocol to the same bytes: the generator on the other side
// was compiled against one of those programs.
test "glue entrypoint boundary marshals as the lowered program of either strategy does" {
    const gpa = std.testing.allocator;
    var diagnostics = std.Io.Writer.Allocating.init(gpa);
    defer diagnostics.deinit();
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        var spec = compileGlueSpec(gpa, &diagnostics.writer, "src/glue/src/DebugGlue.roc", true, reporting.ReportingConfig.initMarkdown(), strategy, std.testing.io) catch |err| {
            std.debug.print("{s}", .{diagnostics.written()});
            return err;
        };
        defer spec.deinit(gpa);
        var boundary = try testEntrypointBoundary(gpa, &spec);
        defer boundary.deinit();
        try std.testing.expectEqual(@as(usize, 1), boundary.argLayouts().len);
        try std.testing.expectEqual(try glueWireDigest(spec.boundary()), try glueWireDigest(glueBoundaryOf(&boundary)));
    }
}

const GlueSchemaLockError = error{GlueSchemaMismatch};

fn expectGlueSchemaEqual(expected: anytype, actual: anytype) GlueSchemaLockError!void {
    if (expected != actual) return error.GlueSchemaMismatch;
}

// Expected wire types are independent of the marshaller implementation. Every
// record field and tag payload is reached through checked schema identity and
// committed LIR layout metadata, never source order or a reconstructed layout.
const GlueProtocolLock = struct {
    schemas: *const lir.CheckedPipeline.RuntimeValueSchemaStore,
    layouts: *const layout.Store,
    /// When set, digests the bytes the marshaller depends on at every record
    /// and tag union the walk reaches: sizes, alignments, each named field's
    /// offset and each named tag's discriminant. Two boundaries with equal
    /// digests marshal every value identically.
    wire: ?*std.hash.Wyhash = null,

    fn digest(self: @This(), values: []const u64) void {
        const hasher = self.wire orelse return;
        hasher.update(std.mem.sliceAsBytes(values));
    }

    fn digestSizeAlign(self: @This(), idx: layout.Idx) void {
        const size_align = self.layouts.layoutSizeAlign(self.layouts.getLayout(idx));
        self.digest(&[_]u64{ size_align.size, size_align.alignment.toByteUnits() });
    }

    const Type = enum {
        u64_,
        str_,
        bool_,
        unit,
        types,
        provides_entry,
        provided_export,
        function_signature,
        callable_signature,
        module_info,
        function_info,
        hosted_info,
        record_field_info,
        type_info,
        file,
        abi_layout,
        abi_details,
        abi_record,
        abi_field,
        abi_union,
        abi_tag,
        rc_plan,
        type_repr,
        record_repr,
        record_field,
        union_repr,
        tag_variant,
        list_u64,
        list_types,
        list_provides_entry,
        list_module_info,
        list_function_info,
        list_hosted_info,
        list_record_field_info,
        list_type_info,
        list_file,
        list_abi_field,
        list_abi_tag,
        list_record_field,
        list_tag_variant,
    };
    const Member = struct { name: []const u8, type: Type };

    fn check(self: @This(), idx: layout.Idx, comptime expected: Type) GlueSchemaLockError!void {
        switch (expected) {
            .u64_ => try expectGlueSchemaEqual(.u64, idx),
            .str_ => try expectGlueSchemaEqual(.str, idx),
            .bool_ => try expectGlueSchemaEqual(.bool, idx),
            .unit => try expectGlueSchemaEqual(.zst, idx),
            .list_u64 => try self.list(idx, .u64_),
            .list_types => try self.list(idx, .types),
            .list_provides_entry => try self.list(idx, .provides_entry),
            .list_module_info => try self.list(idx, .module_info),
            .list_function_info => try self.list(idx, .function_info),
            .list_hosted_info => try self.list(idx, .hosted_info),
            .list_record_field_info => try self.list(idx, .record_field_info),
            .list_type_info => try self.list(idx, .type_info),
            .list_file => try self.list(idx, .file),
            .list_abi_field => try self.list(idx, .abi_field),
            .list_abi_tag => try self.list(idx, .abi_tag),
            .list_record_field => try self.list(idx, .record_field),
            .list_tag_variant => try self.list(idx, .tag_variant),
            .types => try self.record(idx, "Types", &.{
                .{ .name = "modules", .type = .list_module_info }, .{ .name = "provides_entries", .type = .list_provides_entry }, .{ .name = "types", .type = .list_type_info },
            }),
            .provides_entry => try self.record(idx, "ProvidesEntry", &.{ .{ .name = "exported", .type = .provided_export }, .{ .name = "ffi_symbol", .type = .str_ }, .{ .name = "name", .type = .str_ } }),
            .provided_export => try self.tagUnion(idx, "ProvidedExport", &.{ .{ .name = "ProvidedData", .type = .u64_ }, .{ .name = "ProvidedProcedure", .type = .function_signature } }),
            .function_signature => try self.record(idx, "FunctionSignature", &.{ .{ .name = "args", .type = .list_u64 }, .{ .name = "ret", .type = .u64_ } }),
            .callable_signature => try self.tagUnion(idx, "CallableSignature", &.{ .{ .name = "Known", .type = .function_signature }, .{ .name = "Opaque", .type = .unit } }),
            .module_info => try self.record(idx, "ModuleTypeInfo", &.{
                .{ .name = "functions", .type = .list_function_info }, .{ .name = "hosted_functions", .type = .list_hosted_info },
                .{ .name = "main_type", .type = .str_ },               .{ .name = "name", .type = .str_ },
            }),
            .function_info => try self.record(idx, "FunctionInfo", &.{ .{ .name = "name", .type = .str_ }, .{ .name = "type_str", .type = .str_ } }),
            .hosted_info => try self.record(idx, "HostedFunctionInfo", &.{
                .{ .name = "arg_fields", .type = .list_record_field_info }, .{ .name = "arg_type_ids", .type = .list_u64 },
                .{ .name = "ffi_symbol", .type = .str_ },                   .{ .name = "index", .type = .u64_ },
                .{ .name = "name", .type = .str_ },                         .{ .name = "ret_fields", .type = .list_record_field_info },
                .{ .name = "ret_type_id", .type = .u64_ },                  .{ .name = "type_str", .type = .str_ },
            }),
            .record_field_info => try self.record(idx, "RecordFieldInfo", &.{ .{ .name = "name", .type = .str_ }, .{ .name = "type_str", .type = .str_ } }),
            .type_info => try self.record(idx, "TypeInfo", &.{ .{ .name = "layout", .type = .abi_layout }, .{ .name = "rc", .type = .rc_plan }, .{ .name = "repr", .type = .type_repr }, .{ .name = "shape_id", .type = .u64_ } }),
            .file => try self.record(idx, "File", &.{ .{ .name = "content", .type = .str_ }, .{ .name = "name", .type = .str_ } }),
            .abi_layout => try self.record(idx, "AbiLayout", &.{
                .{ .name = "alignment32", .type = .u64_ },    .{ .name = "alignment64", .type = .u64_ }, .{ .name = "contains_refcounted", .type = .bool_ },
                .{ .name = "details", .type = .abi_details }, .{ .name = "size32", .type = .u64_ },      .{ .name = "size64", .type = .u64_ },
            }),
            .abi_details => try self.tagUnion(idx, "AbiLayoutDetails", &.{ .{ .name = "AbiBuiltin", .type = .unit }, .{ .name = "AbiRecord", .type = .abi_record }, .{ .name = "AbiTagUnion", .type = .abi_union } }),
            .abi_record => try self.record(idx, "AbiRecordLayout", &.{.{ .name = "fields", .type = .list_abi_field }}),
            .abi_field => try self.record(idx, "AbiFieldLayout", &.{
                .{ .name = "alignment32", .type = .u64_ },    .{ .name = "alignment64", .type = .u64_ }, .{ .name = "is_padding", .type = .bool_ },
                .{ .name = "name", .type = .str_ },           .{ .name = "offset32", .type = .u64_ },    .{ .name = "offset64", .type = .u64_ },
                .{ .name = "original_index", .type = .u64_ }, .{ .name = "size32", .type = .u64_ },      .{ .name = "size64", .type = .u64_ },
                .{ .name = "type_id", .type = .u64_ },
            }),
            .abi_union => try self.record(idx, "AbiTagUnionLayout", &.{
                .{ .name = "discriminant_offset32", .type = .u64_ }, .{ .name = "discriminant_offset64", .type = .u64_ },
                .{ .name = "discriminant_size", .type = .u64_ },     .{ .name = "has_payload", .type = .bool_ },
                .{ .name = "tags", .type = .list_abi_tag },
            }),
            .abi_tag => try self.record(idx, "AbiTagLayout", &.{
                .{ .name = "discriminant", .type = .u64_ },             .{ .name = "name", .type = .str_ },                .{ .name = "payload", .type = .list_u64 },
                .{ .name = "payload_fields", .type = .list_abi_field }, .{ .name = "payload_alignment32", .type = .u64_ }, .{ .name = "payload_alignment64", .type = .u64_ },
                .{ .name = "payload_size32", .type = .u64_ },           .{ .name = "payload_size64", .type = .u64_ },
            }),
            .rc_plan => try self.tagUnion(idx, "HostRcPlan", &.{ .{ .name = "RcNoop", .type = .unit }, .{ .name = "RcRefcounted", .type = .unit }, .{ .name = "RcRocReleased", .type = .unit } }),
            .type_repr => try self.tagUnion(idx, "TypeRepr", &.{
                .{ .name = "RocBool", .type = .unit },                         .{ .name = "RocBox", .type = .u64_ },   .{ .name = "RocDec", .type = .unit },
                .{ .name = "RocErasedCallable", .type = .callable_signature }, .{ .name = "RocF32", .type = .unit },   .{ .name = "RocF64", .type = .unit },
                .{ .name = "RocI128", .type = .unit },                         .{ .name = "RocI16", .type = .unit },   .{ .name = "RocI32", .type = .unit },
                .{ .name = "RocI64", .type = .unit },                          .{ .name = "RocI8", .type = .unit },    .{ .name = "RocList", .type = .u64_ },
                .{ .name = "RocRecord", .type = .record_repr },                .{ .name = "RocStr", .type = .unit },   .{ .name = "RocTagUnion", .type = .union_repr },
                .{ .name = "RocU128", .type = .unit },                         .{ .name = "RocU16", .type = .unit },   .{ .name = "RocU32", .type = .unit },
                .{ .name = "RocU64", .type = .unit },                          .{ .name = "RocU8", .type = .unit },    .{ .name = "RocU8x16", .type = .unit },
                .{ .name = "RocI8x16", .type = .unit },                        .{ .name = "RocU16x8", .type = .unit }, .{ .name = "RocI16x8", .type = .unit },
                .{ .name = "RocU32x4", .type = .unit },                        .{ .name = "RocI32x4", .type = .unit }, .{ .name = "RocU64x2", .type = .unit },
                .{ .name = "RocI64x2", .type = .unit },                        .{ .name = "RocUnit", .type = .unit },  .{ .name = "RocUnknown", .type = .str_ },
            }),
            .record_repr => try self.record(idx, "RecordRepr", &.{ .{ .name = "anonymous", .type = .bool_ }, .{ .name = "fields", .type = .list_record_field }, .{ .name = "name", .type = .str_ } }),
            .record_field => try self.record(idx, "RecordField", &.{ .{ .name = "is_padding", .type = .bool_ }, .{ .name = "name", .type = .str_ }, .{ .name = "type_id", .type = .u64_ } }),
            .union_repr => try self.record(idx, "TagUnionRepr", &.{ .{ .name = "name", .type = .str_ }, .{ .name = "tags", .type = .list_tag_variant } }),
            .tag_variant => try self.record(idx, "TagVariant", &.{ .{ .name = "name", .type = .str_ }, .{ .name = "payload", .type = .list_u64 } }),
        }
    }

    fn list(self: @This(), idx: layout.Idx, comptime element: Type) GlueSchemaLockError!void {
        const value = self.layouts.getLayout(idx);
        try expectGlueSchemaEqual(.list, value.tag);
        try self.check(value.getIdx(), element);
    }

    fn record(self: @This(), idx: layout.Idx, comptime name: []const u8, comptime fields: []const Member) GlueSchemaLockError!void {
        const value = self.layouts.getLayout(idx);
        try expectGlueSchemaEqual(.struct_, value.tag);
        const schema = for (self.schemas.records.items) |candidate| {
            if (std.mem.eql(u8, name, candidate.type_name)) break candidate;
        } else return error.GlueSchemaMismatch;
        try expectGlueSchemaEqual(fields.len, schema.fields.len);
        try expectGlueSchemaEqual(fields.len, self.layouts.getStructInfo(value).fields.len);
        self.digestSizeAlign(idx);
        inline for (fields) |field| {
            const logical_index = schema.fieldLogicalIndex(field.name) orelse return error.GlueSchemaMismatch;
            const field_layout = self.layouts.getStructFieldLayoutByOriginalIndex(value.getStruct().idx, logical_index);
            self.digest(&[_]u64{self.layouts.getStructFieldOffsetByOriginalIndex(value.getStruct().idx, logical_index)});
            try self.check(field_layout, field.type);
        }
    }

    fn tagUnion(self: @This(), idx: layout.Idx, comptime name: []const u8, comptime tags: []const Member) GlueSchemaLockError!void {
        const value = self.layouts.getLayout(idx);
        try expectGlueSchemaEqual(.tag_union, value.tag);
        const schema = for (self.schemas.tag_unions.items) |candidate| {
            if (std.mem.eql(u8, name, candidate.type_name)) break candidate;
        } else return error.GlueSchemaMismatch;
        const info = self.layouts.getTagUnionInfo(value);
        try expectGlueSchemaEqual(tags.len, schema.tags.len);
        try expectGlueSchemaEqual(tags.len, info.variants.len);
        self.digestSizeAlign(idx);
        inline for (tags) |tag| {
            const discriminant = schema.tagDiscriminant(tag.name) orelse return error.GlueSchemaMismatch;
            if (discriminant >= info.variants.len) return error.GlueSchemaMismatch;
            self.digest(&[_]u64{discriminant});
            self.digestSizeAlign(info.variants.get(discriminant).payload_layout);
            try self.check(info.variants.get(discriminant).payload_layout, tag.type);
        }
    }
};

fn checkGluePlatformMarshallingSchema(boundary: GlueBoundary) GlueSchemaLockError!void {
    return lockGluePlatformMarshalling(boundary, null);
}

/// Check `boundary` against the protocol and digest its wire layout.
fn glueWireDigest(boundary: GlueBoundary) GlueSchemaLockError!u64 {
    var hasher = std.hash.Wyhash.init(0);
    try lockGluePlatformMarshalling(boundary, &hasher);
    return hasher.final();
}

fn lockGluePlatformMarshalling(boundary: GlueBoundary, wire: ?*std.hash.Wyhash) GlueSchemaLockError!void {
    const lock = GlueProtocolLock{ .schemas = boundary.schemas, .layouts = boundary.layouts, .wire = wire };
    try lock.check(boundary.types_layout, .list_types);
    try lock.tagUnion(boundary.ret_layout, "Builtin.Try", &.{ .{ .name = "Err", .type = .str_ }, .{ .name = "Ok", .type = .list_file } });
}

// Deliberately mutate checked Roc declarations, not a handwritten layout table.
// Each change must fail the same lock that checks the unmodified platform.
test "glue platform schema lock rejects field rename addition and type mutation" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    const mutations = [_]struct { path: []const u8, source: []const u8 }{
        .{ .path = "Types.roc", .source = "import ModuleTypeInfo\nimport TypeInfo\nimport ProvidesEntry\nTypes := { modules : List(ModuleTypeInfo), provides_entries : List(ProvidesEntry), types : List(TypeInfo), added : U64 }" },
        .{ .path = "ProvidesEntry.roc", .source = "import ProvidedExport\nProvidesEntry := { exported : ProvidedExport, ffi_symbol : Str, name : Str, type_id : U64 }" },
        .{ .path = "ProvidedExport.roc", .source = "import FunctionSignature\nProvidedExport := [ProvidedData(U32), ProvidedProcedure(FunctionSignature)]" },
        .{ .path = "FunctionSignature.roc", .source = "FunctionSignature := { args : List(U64), result : U64 }" },
        .{ .path = "CallableSignature.roc", .source = "import FunctionSignature\nCallableSignature := [Known(FunctionSignature), Opaque(U64)]" },
        .{ .path = "TypeInfo.roc", .source = "import AbiLayout\nimport HostRcPlan\nimport TypeRepr\nTypeInfo := { layout : AbiLayout, rc : Bool, repr : TypeRepr, shape_id : U64 }" },
        .{ .path = "TypeInfo.roc", .source = "import HostRcPlan\nimport TypeRepr\nTypeInfo := { layout : U64, rc : HostRcPlan, repr : TypeRepr, shape_id : U64 }" },
        .{ .path = "TypeInfo.roc", .source = "import AbiLayout\nimport HostRcPlan\nTypeInfo := { layout : AbiLayout, rc : HostRcPlan, repr : U64, shape_id : U64 }" },
        .{ .path = "TypeInfo.roc", .source = "import AbiLayout\nimport HostRcPlan\nimport TypeRepr\nTypeInfo := { layout : AbiLayout, rc : HostRcPlan, repr : TypeRepr, shape_id : U32 }" },
        .{ .path = "RecordField.roc", .source = "RecordField := { is_padding : Bool, name : Str, type_id : U32 }" },
        .{ .path = "HostRcPlan.roc", .source = "HostRcPlan := [RcNoop(U64), RcRefcounted, RcRocReleased]" },
    };
    for (mutations) |mutation| {
        var tmp = std.testing.tmpDir(.{});
        defer tmp.cleanup();
        try tmp.dir.createDirPath(io, "platform");
        var source_dir = try std.Io.Dir.cwd().openDir(io, "src/glue/platform", .{ .iterate = true });
        defer source_dir.close(io);
        var iterator = source_dir.iterate();
        while (try iterator.next(io)) |entry| {
            if (entry.kind != .file or !std.mem.endsWith(u8, entry.name, ".roc")) continue;
            const destination = try std.fs.path.join(gpa, &.{ "platform", entry.name });
            defer gpa.free(destination);
            try source_dir.copyFile(entry.name, tmp.dir, destination, io, .{});
        }
        // These modules hold a glue spec's helper functions, which read the
        // marshalled records' fields. No marshalled record reaches one, so
        // each is empty here and the mutated platform still checks.
        inline for (.{ "ArgShape", "GlueInput", "TypeNamePlan", "TypeTable" }) |helper| {
            try tmp.dir.writeFile(io, .{ .sub_path = "platform/" ++ helper ++ ".roc", .data = helper ++ " := [].{}\n" });
        }
        const mutation_path = try std.fs.path.join(gpa, &.{ "platform", mutation.path });
        defer gpa.free(mutation_path);
        try tmp.dir.writeFile(io, .{ .sub_path = mutation_path, .data = mutation.source });
        try tmp.dir.writeFile(io, .{ .sub_path = "main.roc", .data =
            \\app [make_glue] { pf: platform "platform/main.roc" }
            \\import pf.Types
            \\import pf.File
            \\make_glue : List(Types) -> Try(List(File), Str)
            \\make_glue = |input| {
            \\    dbg input
            \\    Ok([])
            \\}
        });
        const app_path = try tmp.dir.realPathFileAlloc(io, "main.roc", gpa);
        defer gpa.free(app_path);
        var diagnostics = std.Io.Writer.Allocating.init(gpa);
        defer diagnostics.deinit();
        var spec = compileGlueSpec(gpa, &diagnostics.writer, app_path, true, reporting.ReportingConfig.initMarkdown(), .lss, io) catch |err| {
            std.debug.print("{s}", .{diagnostics.written()});
            return err;
        };
        defer spec.deinit(gpa);
        try std.testing.expectError(error.GlueSchemaMismatch, checkGluePlatformMarshallingSchema(spec.boundary()));
        var boundary = try testEntrypointBoundary(gpa, &spec);
        defer boundary.deinit();
        try std.testing.expectError(error.GlueSchemaMismatch, checkGluePlatformMarshallingSchema(glueBoundaryOf(&boundary)));
    }
}

/// Builds a single-file platform, registers each provided export's signature
/// with one `TypeTable` the way `rocGlueInner` does, attaches committed
/// layouts, and hands the table and the exports' result entries to `checkTable`.
const GlueTypeTableCheckError = error{ TestUnexpectedResult, TestExpectedEqual };

const GlueTypeTableTestError = std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError ||
    compile.build.InitError ||
    compile.build.BuildRootError ||
    TypeTableError ||
    lir.CheckedPipeline.HostedBindingError ||
    GlueTypeTableCheckError;

fn expectGlueTypeTable(source: []const u8, comptime checkTable: fn (table: *const TypeTable, results: []const u64) GlueTypeTableCheckError!void) GlueTypeTableTestError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "main.roc", .data = source });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "main.roc", gpa);
    defer gpa.free(path);
    var env = try BuildEnv.init(gpa, .single_threaded, 1, RocTarget.detectNative(), cwd, io, .lss);
    defer env.deinit();
    try env.build(path);
    var diagnostics = std.Io.Writer.Allocating.init(gpa);
    defer diagnostics.deinit();
    const counts = try env.renderDiagnostics(&diagnostics.writer, reporting.ReportingConfig.initMarkdown());
    if (counts.errors != 0) std.debug.print("{s}", .{diagnostics.written()});
    try std.testing.expectEqual(@as(u32, 0), counts.errors);
    const modules = try env.getModulesInSerializationOrder(gpa);
    defer gpa.free(modules);
    var artifacts = ArtifactKeyMap.init(gpa);
    defer artifacts.deinit();
    var platform: ?*const CheckedArtifact.CheckedModuleArtifact = null;
    for (modules) |mod| {
        const artifact = mod.semantic.checked_artifact orelse continue;
        try artifacts.put(artifact.key.digest(), artifact);
        if (mod.is_platform_main) platform = artifact;
    }
    const artifact = platform orelse return error.TestUnexpectedResult;
    const exports = artifact.provided_exports.exports.items();

    var table = TypeTable.init(gpa, &artifacts);
    defer table.deinit();
    const results = try gpa.alloc(u64, exports.len);
    defer gpa.free(results);
    for (exports, results) |provided, *result| {
        table.boundary_value_name = artifact.canonical_names.exportNameText(provided.procedure.source_name);
        const signature = table.providedProcedureSignature(artifact, provided.procedure.checked_type) catch |err| {
            if (table.unresolved_error) |msg| std.debug.print("{s}\n", .{msg});
            return err;
        };
        gpa.free(signature.arg_ids);
        result.* = signature.ret_id;
    }
    table.boundary_value_name = null;
    try table.attachAbiLayouts(&env);
    try checkTable(&table, results);
}

fn issue13715Payload(table: *const TypeTable, root: u64, tag_name: []const u8) u64 {
    for (table.entries.items[@intCast(root)].repr.tag_union.tags) |tag| {
        if (std.mem.eql(u8, tag.name, tag_name)) return tag.payload_ids[0];
    }
    std.debug.panic("glue entry {d} has no `{s}` tag", .{ root, tag_name });
}

// https://github.com/roc-lang/roc/issues/13715: a generic nominal whose
// backing applies another generic nominal to a composite argument that
// mentions its own parameter. Each instantiation of the outer nominal is a
// different type all the way down.
test "issue 13715: record argument mentioning the parameter is converted per instantiation" {
    // `N0({})` and `N0(F64)` have different `Ok` payloads (`{ a : {} }` and
    // `{ a : F64 }`), so each gets its own glue entry and committed layout.
    try expectGlueTypeTable(
        \\platform "repro"
        \\    requires { unused : {} -> {} }
        \\    exposes []
        \\    packages {}
        \\    provides {
        \\        "entry_0": entry_0,
        \\        "entry_1": entry_1,
        \\    }
        \\    targets: {}
        \\
        \\N0(p0) := Try({ a : p0 }, Str)
        \\
        \\entry_0 : {} -> N0({})
        \\entry_0 = |_| N0.(Ok({ a: {} }))
        \\
        \\entry_1 : {} -> N0(F64)
        \\entry_1 = |_| N0.(Ok({ a: 2.5 }))
    , struct {
        fn check(table: *const TypeTable, results: []const u64) GlueTypeTableCheckError!void {
            const payload_0 = issue13715Payload(table, results[0], "Ok");
            const payload_1 = issue13715Payload(table, results[1], "Ok");
            try std.testing.expect(payload_0 != payload_1);
            try std.testing.expectEqual(@as(u64, 0), table.entries.items[@intCast(payload_0)].abi.?.size_align.size64);
            try std.testing.expectEqual(@as(u64, 8), table.entries.items[@intCast(payload_1)].abi.?.size_align.size64);
        }
    }.check);
}

test "issue 13715: tag union argument mentioning the parameter is converted per instantiation" {
    // A tag union argument mentioning the parameter.
    try expectGlueTypeTable(
        \\platform "repro"
        \\    requires { unused : {} -> {} }
        \\    exposes []
        \\    packages {}
        \\    provides {
        \\        "entry_0": entry_0,
        \\        "entry_1": entry_1,
        \\    }
        \\    targets: {}
        \\
        \\N0(p0) := Try(U64, [G(p0), D])
        \\
        \\entry_0 : {} -> N0(U8)
        \\entry_0 = |_| N0.(Err(G(1)))
        \\
        \\entry_1 : {} -> N0(Str)
        \\entry_1 = |_| N0.(Err(G("x")))
    , struct {
        fn check(table: *const TypeTable, results: []const u64) GlueTypeTableCheckError!void {
            const g_0 = issue13715Payload(table, issue13715Payload(table, results[0], "Err"), "G");
            const g_1 = issue13715Payload(table, issue13715Payload(table, results[1], "Err"), "G");
            try std.testing.expect(table.entries.items[@intCast(g_0)].repr == .u8_);
            try std.testing.expect(table.entries.items[@intCast(g_1)].repr == .str_);
        }
    }.check);
}

test "issue 13715: boxed argument mentioning the parameter is converted per instantiation" {
    // `Box(U8)` and `Box(Str)` share a layout, so conflating them corrupts
    // the generated element type without tripping any layout check.
    try expectGlueTypeTable(
        \\platform "repro"
        \\    requires { unused : {} -> {} }
        \\    exposes []
        \\    packages {}
        \\    provides {
        \\        "entry_0": entry_0,
        \\        "entry_1": entry_1,
        \\    }
        \\    targets: {}
        \\
        \\N0(p0) := List(p0)
        \\N1(p0) := N0(Box(p0))
        \\
        \\entry_0 : {} -> N1(U8)
        \\entry_0 = |_| N1.(N0.([]))
        \\
        \\entry_1 : {} -> N1(Str)
        \\entry_1 = |_| N1.(N0.([]))
    , struct {
        fn check(table: *const TypeTable, results: []const u64) GlueTypeTableCheckError!void {
            var boxed: [2]CollectedTypeRepr = undefined;
            for (results, &boxed) |root, *repr| {
                const elem = table.entries.items[@intCast(root)].repr.list.elem_id;
                repr.* = table.entries.items[@intCast(table.entries.items[@intCast(elem)].repr.box.inner_id)].repr;
            }
            try std.testing.expect(boxed[0] == .u8_);
            try std.testing.expect(boxed[1] == .str_);
        }
    }.check);
}

test "issue 13715: recursive nominal opened at a composite argument reuses its entry in progress" {
    // A recursive nominal opened at a composite argument: its backing's
    // recursive reference reads that argument in the outer opening's context,
    // so it is the same open and resolves to the entry in progress.
    try expectGlueTypeTable(
        \\platform "repro"
        \\    requires { unused : {} -> {} }
        \\    exposes []
        \\    packages {}
        \\    provides {
        \\        "entry_0": entry_0,
        \\        "entry_1": entry_1,
        \\    }
        \\    targets: {}
        \\
        \\T(a) := [L(a), N(Box(T(a)))]
        \\N0(p0) := T({ a : p0 })
        \\
        \\entry_0 : {} -> N0(U8)
        \\entry_0 = |_| N0.(T.(L({ a: 1 })))
        \\
        \\entry_1 : {} -> N0(Str)
        \\entry_1 = |_| N0.(T.(L({ a: "x" })))
    , struct {
        fn check(table: *const TypeTable, results: []const u64) GlueTypeTableCheckError!void {
            for (results) |root| {
                const node = issue13715Payload(table, root, "N");
                const inner = table.entries.items[@intCast(node)].repr.box.inner_id;
                try std.testing.expectEqual(node, issue13715Payload(table, inner, "N"));
            }
            const field_0 = table.entries.items[@intCast(issue13715Payload(table, results[0], "L"))].repr.record.fields[0].type_id;
            const field_1 = table.entries.items[@intCast(issue13715Payload(table, results[1], "L"))].repr.record.fields[0].type_id;
            try std.testing.expect(table.entries.items[@intCast(field_0)].repr == .u8_);
            try std.testing.expect(table.entries.items[@intCast(field_1)].repr == .str_);
        }
    }.check);
}

test "issue 13715: nested reopen of a nominal in progress is a different instantiation" {
    // Opening `N1(N1(p1))` inside `N2`, itself inside `N1(N2(...))`, reaches
    // the same declaration-space arguments as the enclosing `N1` open that is
    // still in progress. It is a different instantiation, so it is converted
    // rather than reusing that unfinished entry.
    try expectGlueTypeTable(
        \\platform "repro"
        \\    requires { unused : {} -> {} }
        \\    exposes []
        \\    packages {}
        \\    provides { "entry_0": entry_0 }
        \\    targets: {}
        \\
        \\N1(p0) := Try(Try(p0, p0), I32)
        \\N2(p0, p1) := Try(N1(U8), N1(N1(p1)))
        \\
        \\entry_0 : {} -> N1(N2(U64, U64))
        \\entry_0 = |_| N1.(Err(7))
    , struct {
        fn check(table: *const TypeTable, results: []const u64) GlueTypeTableCheckError!void {
            // N1(N2(U64, U64)) -> Ok: Try(N2, N2) -> Ok: N2(U64, U64)
            // -> Err: N1(N1(U64)) -> Ok: Try(N1(U64), N1(U64)) -> Ok: N1(U64)
            // -> Ok: Try(U64, U64) -> Ok: U64
            var entry = results[0];
            for ([_][]const u8{ "Ok", "Ok", "Err", "Ok", "Ok", "Ok", "Ok" }) |tag| {
                entry = issue13715Payload(table, entry, tag);
            }
            try std.testing.expect(table.entries.items[@intCast(entry)].repr == .u64_);
        }
    }.check);
}

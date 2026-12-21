//! CLI Problem Types
//!
//! Structured error types for CLI operations. Each variant contains
//! the context needed to generate a helpful error message.
//!
//! Usage:
//!   const problem = CliProblem{ .file_not_found = .{ .path = "app.roc" } };
//!   var report = try problem.toReport(allocator);
//!   defer report.deinit();

const std = @import("std");
const Allocator = std.mem.Allocator;
const reporting = @import("reporting");
const Report = reporting.Report;
const Severity = reporting.Severity;
const backend = @import("backend");
const linker = @import("linker.zig");
const lir = @import("lir");
const unbundle = @import("unbundle");
const cli_args = @import("cli_args.zig");
const compile = @import("compile");
const install_store = @import("install.zig");

/// A symbol a wasm image needs that nothing it may resolve to defines.
pub const WasmMissingSymbol = struct {
    name: []const u8,
    kind: enum { data, table },
    /// The image that needs it.
    needed_by: enum { host, support, unit },
};

/// Errors that can be attached to structured CLI problem reports.
pub const ReportedError =
    Allocator.Error ||
    backend.wasm.WasmModule.MergeError ||
    backend.wasm.WasmModule.ParseError ||
    linker.LinkError ||
    lir.LirImage.ImageError ||
    std.zig.system.DetectError ||
    unbundle.download.DownloadError ||
    std.Io.Dir.AccessError ||
    std.Io.Dir.CreateDirError ||
    std.Io.Dir.CreateDirPathError ||
    std.Io.Dir.CopyFileError ||
    std.Io.Dir.DeleteFileError ||
    std.Io.Dir.OpenError ||
    std.Io.Dir.ReadFileAllocError ||
    std.Io.Dir.RealPathFileAllocError ||
    std.Io.Dir.StatFileError ||
    std.Io.Dir.WriteFileError ||
    std.Io.File.OpenError ||
    std.Io.File.ReadPositionalError ||
    std.Io.File.Reader.Error ||
    std.Io.File.StatError ||
    std.Io.File.SyncError ||
    std.Io.File.Writer.Error ||
    std.process.Child.WaitError ||
    std.process.RunError ||
    std.process.SpawnError ||
    error{
        ArchiveWriteFailed,
        ImportLibraryWriteFailed,
        BrokenDocLinks,
        BuiltinsExtractionFailed,
        CheckFailed,
        CliError,
        CompilationFailed,
        Crash,
        DivisionByZero,
        DocsFailed,
        EmptyArchive,
        EndOfStream,
        EntrypointNotFound,
        ExpectErr,
        ExpectedAppHeader,
        ExpectedPlatformString,
        FailedToCreateUniqueTempDir,
        FdConfigFailed,
        FileNotFound,
        FormattingFailed,
        HandleInheritanceFailed,
        HashMismatch,
        Internal,
        InvalidArguments,
        InvalidDependency,
        InvalidFilename,
        InvalidHash,
        InvalidLirImage,
        InvalidMagic,
        InvalidPackageName,
        InvalidPath,
        InvalidTarget,
        InvalidUtf8,
        LLVMCompilationFailed,
        LLVMNotAvailable,
        MissingBundleFiles,
        MissingFilesDirectory,
        MissingTargetFile,
        MissingTargetsSection,
        NativeCompilationFailed,
        NoCacheDir,
        NoHomeDirectory,
        NoPlatformSource,
        NotAnAppHeader,
        SourceTokenizationFailed,
        PathAlreadyExists,
        PathOutsideWorkspace,
        PlatformNotSupported,
        ProcessCreationFailed,
        ProcessExitCodeFailed,
        ProcessWaitFailed,
        ReadFailed,
        RelativeXdgCacheHome,
        ResolutionFailed,
        RuntimeError,
        TempDirCreation,
        TestsFailed,
        TypeCheckingFailed,
        UnbundleFailed,
        Unexpected,
        UnexpectedResult,
        UnsupportedCrossCompilation,
        UnsupportedHeader,
        UnsupportedLowLevel,
        UnsupportedTarget,
        UnsupportedWatchMode,
        WasmOutputWriteFailed,
    };

/// The setting that chose the folder a program is linked into
pub const OutputFolderChoice = enum { output, cache, install };

/// Structured CLI errors with context for helpful error messages
pub const CliProblem = union(enum) {
    // Command Line Problems

    /// The command line arguments could not be parsed
    invalid_arguments: cli_args.ArgProblem,

    // Target Limit Problems

    /// A platform boundary function takes more wasm parameters than an engine
    /// loads, and the host fixes its signature
    wasm_host_parameter_limit: struct {
        symbol: []const u8,
        direction: WasmHostDirection,
        param_count: u32,
        limit: u32,
    },

    /// The program, or `module` alone, has more code than arm32's branches
    /// reach
    arm32_code_too_large: struct {
        module: ?[]const u8,
        limit: u64,
    },

    // File I/O Problems

    /// File was not found at the specified path
    file_not_found: struct {
        path: []const u8,
        context: FileContext = .source_file,
    },

    /// Failed to read file contents
    file_read_failed: struct {
        path: []const u8,
        err: ReportedError,
    },

    /// Failed to write file
    file_write_failed: struct {
        path: []const u8,
        err: ReportedError,
    },

    /// Failed to create directory
    directory_create_failed: struct {
        path: []const u8,
        err: ReportedError,
    },

    /// Directory does not exist
    directory_not_found: struct {
        path: []const u8,
    },

    /// Failed to create temporary directory
    temp_dir_failed: struct {
        err: ReportedError,
    },

    /// Cache directory unavailable
    cache_dir_unavailable: struct {
        reason: []const u8,
    },

    /// An XDG base directory variable holds a relative path
    relative_xdg_dir: struct {
        location: XdgLocation,
        value: []const u8,
    },

    // Platform Problems

    /// App file doesn't specify a platform
    no_platform_found: struct {
        app_path: []const u8,
    },

    /// A file has a top-level `expect!` but its platform cannot run effects
    /// in isolation on this machine
    isolated_effects_unsupported: struct {
        platform_path: []const u8,
        target: []const u8,
    },

    /// A `roc repl` input performs effects but the session's platform cannot
    /// run effects in isolation
    repl_effects_unsupported: struct {
        platform_path: []const u8,
        /// The target the platform lacks an isolated link for, or null when
        /// it has one for no target at all.
        target: ?[]const u8,
    },

    /// A platform with app requirements was built without an app
    platform_requires_app: struct {
        platform_path: []const u8,
    },

    /// Platform source file missing
    platform_source_not_found: struct {
        platform_path: []const u8,
        searched_paths: []const []const u8,
    },

    /// Missing required module in platform
    missing_platform_module: struct {
        module_name: []const u8,
        platform_path: []const u8,
    },

    /// Type not exposed by module
    missing_type_in_module: struct {
        module_name: []const u8,
        type_name: []const u8,
    },

    /// Circular dependency in platform modules
    circular_platform_dependency: struct {
        module_chain: []const []const u8,
    },

    /// Invalid app header - missing platform package declaration
    invalid_app_header: struct {
        app_path: []const u8,
    },

    // Build/Compilation Problems

    /// `roc build` is not supported for headerless apps
    build_not_supported_for_headerless: struct {
        app_path: []const u8,
    },

    /// A stack-first wasm platform's maximum memory reaches the addresses a
    /// stack pointer wrapped below 0 lands on, so an overflow could write
    /// memory instead of trapping.
    wasm_maximum_memory_too_large: struct {
        target: []const u8,
        maximum_memory: u64,
        limit: u64,
        stack_size: u64,
    },

    /// The requested optimization level is not implemented for this command
    unsupported_opt_level: struct {
        command: []const u8,
        opt: []const u8,
    },

    /// Compilation produced errors
    compilation_failed: struct {
        path: []const u8,
        error_count: usize,
    },

    /// A command failed without reporting anything. Recorded by the top level
    /// so the process never exits non-zero having printed nothing, which is
    /// indistinguishable to the user from a crash.
    unreported_error: struct {
        err_name: []const u8,
    },

    /// Linker failed
    linker_failed: struct {
        err: ReportedError,
        target: []const u8,
    },

    /// The linker cannot write into a folder with a `%` in its name
    /// (`linker.percentFolder`)
    percent_in_output_folder: struct {
        folder: []const u8,
        chosen_by: OutputFolderChoice,
    },

    /// The link needed symbols in the compiler's own namespace that nothing
    /// defined, which only a compiler bug can cause
    undefined_compiler_symbols: struct {
        symbols: []const []const u8,
        target_format: []const u8,
    },

    /// The platform's host inputs do not define symbols the app references
    missing_host_symbols: struct {
        symbols: []const []const u8,
        target: []const u8,
    },

    /// A value the app provides to the host is larger than the room a dev
    /// executable keeps for one
    provided_value_too_large: struct {
        symbol: []const u8,
        size: u64,
        limit: u64,
        target: []const u8,
    },

    /// The app's code and data do not fit the addresses a dev executable
    /// keeps for them
    dev_program_too_large: struct {
        target: []const u8,
    },

    /// A wasm module would exceed a limit every WebAssembly engine enforces
    wasm_engine_limit: struct {
        what: []const u8,
        count: u64,
        limit: u64,
        target: []const u8,
    },

    /// The platform's wasm `exports:` name symbols nothing defines
    wasm_exports_undefined: struct {
        symbols: []const []const u8,
        target: []const u8,
    },

    /// The platform's `provides` names symbols its checked module does not
    /// define
    provides_undefined: struct {
        symbols: []const []const u8,
        target: []const u8,
    },

    /// Parts of a wasm program need data symbols or tables nothing that
    /// may define them defines
    wasm_symbols_undefined: struct {
        symbols: []const WasmMissingSymbol,
        target: []const u8,
    },

    /// Two parts of a wasm program import one host function with
    /// different signatures
    wasm_import_conflict: struct {
        symbol: []const u8,
        target: []const u8,
    },

    /// The platform's wasm memory configuration does not fit the program
    wasm_memory_layout: struct {
        what: []const u8,
        needed: u64,
        configured: u64,
        target: []const u8,
    },

    /// A wasm host input holds something a dev build cannot link
    wasm_host_unsupported: struct {
        reason: []const u8,
        target: []const u8,
    },

    /// Object compilation failed
    object_compilation_failed: struct {
        path: []const u8,
        err: ReportedError,
    },

    /// Shim generation failed
    shim_generation_failed: struct {
        err: ReportedError,
    },

    // URL/Download Problems

    /// Invalid URL format
    invalid_url: struct {
        url: []const u8,
        reason: []const u8,
    },

    /// `roc bump` could not compare the packages
    bump_failed: struct {
        title: []const u8,
        message: []const u8,
    },

    /// Download failed
    download_failed: struct {
        url: []const u8,
        err: ReportedError,
    },

    /// Package not found in cache
    package_cache_error: struct {
        package: []const u8,
        reason: []const u8,
    },

    // Install Problems

    /// `roc install` was given an invalid shorthand name
    invalid_shorthand: struct {
        name: []const u8,
    },

    /// The shorthand is already installed from a different URL
    shorthand_conflict: struct {
        name: []const u8,
        existing_url: []const u8,
        new_url: []const u8,
    },

    /// No installation exists under this shorthand for this compiler version
    unknown_shorthand: struct {
        name: []const u8,
    },

    /// An installed entry exists but its contents are missing or invalid
    install_entry_corrupt: struct {
        name: []const u8,
        path: []const u8,
        reason: []const u8,
    },

    /// The persistent install directory could not be determined
    install_dir_unavailable: struct {
        reason: []const u8,
    },

    /// The downloaded bundle has no main.roc at its root
    install_bundle_missing_main: struct {
        url: []const u8,
        searched_path: []const u8,
    },

    /// Publishing a completed installation into place failed
    install_publish_failed: struct {
        name: []const u8,
        err: ReportedError,
    },

    // Process/Runtime Problems

    /// Child process failed to spawn
    child_process_spawn_failed: struct {
        command: []const u8,
        err: ReportedError,
    },

    /// Child process exited with error
    child_process_failed: struct {
        command: []const u8,
        exit_code: u32,
    },

    /// Child process was signaled
    child_process_signaled: struct {
        command: []const u8,
        signal: u32,
    },

    /// Child process wait failed
    child_process_wait_failed: struct {
        command: []const u8,
        err: ReportedError,
    },

    /// Shared memory operation failed
    shared_memory_failed: struct {
        operation: []const u8,
        err: ReportedError,
    },

    // Module/Header Problems

    /// Expected app header but found something else
    expected_app_header: struct {
        path: []const u8,
        found: []const u8,
    },

    /// Expected platform string in app header
    expected_platform_string: struct {
        path: []const u8,
    },

    /// Module initialization failed
    module_init_failed: struct {
        path: []const u8,
        err: ReportedError,
    },

    /// No exports found in module
    no_exports_found: struct {
        path: []const u8,
    },

    // Methods

    /// Returns the severity level for this problem
    pub fn severity(self: CliProblem) Severity {
        return switch (self) {
            // Fatal errors - cannot continue
            .invalid_arguments,
            .wasm_host_parameter_limit,
            .arm32_code_too_large,
            .file_not_found,
            .no_platform_found,
            .isolated_effects_unsupported,
            .repl_effects_unsupported,
            .platform_requires_app,
            .build_not_supported_for_headerless,
            .unsupported_opt_level,
            .wasm_maximum_memory_too_large,
            .compilation_failed,
            .unreported_error,
            .linker_failed,
            .percent_in_output_folder,
            .undefined_compiler_symbols,
            .missing_host_symbols,
            .provided_value_too_large,
            .dev_program_too_large,
            .wasm_engine_limit,
            .wasm_exports_undefined,
            .provides_undefined,
            .wasm_symbols_undefined,
            .wasm_import_conflict,
            .wasm_memory_layout,
            .wasm_host_unsupported,
            => .fatal,

            // Runtime errors - operation failed
            .file_read_failed,
            .file_write_failed,
            .directory_create_failed,
            .directory_not_found,
            .temp_dir_failed,
            .cache_dir_unavailable,
            .relative_xdg_dir,
            .platform_source_not_found,
            .missing_platform_module,
            .missing_type_in_module,
            .circular_platform_dependency,
            .invalid_app_header,
            .object_compilation_failed,
            .shim_generation_failed,
            .invalid_url,
            .bump_failed,
            .download_failed,
            .package_cache_error,
            .invalid_shorthand,
            .shorthand_conflict,
            .unknown_shorthand,
            .install_entry_corrupt,
            .install_dir_unavailable,
            .install_bundle_missing_main,
            .install_publish_failed,
            .child_process_spawn_failed,
            .child_process_failed,
            .child_process_signaled,
            .child_process_wait_failed,
            .shared_memory_failed,
            .expected_app_header,
            .expected_platform_string,
            .module_init_failed,
            .no_exports_found,
            => .runtime_error,
        };
    }

    /// Generate a Report from this problem
    pub fn toReport(self: CliProblem, allocator: Allocator) Allocator.Error!Report {
        return switch (self) {
            .invalid_arguments => |problem| try createInvalidArgumentsReport(allocator, problem),
            .wasm_host_parameter_limit => |info| try createWasmHostParameterLimitReport(allocator, info),
            .arm32_code_too_large => |info| try createArm32CodeTooLargeReport(allocator, info),
            .file_not_found => |info| try createFileNotFoundReport(allocator, info),
            .file_read_failed => |info| try createFileReadFailedReport(allocator, info),
            .file_write_failed => |info| try createFileWriteFailedReport(allocator, info),
            .directory_create_failed => |info| try createDirectoryCreateFailedReport(allocator, info),
            .directory_not_found => |info| try createDirectoryNotFoundReport(allocator, info),
            .temp_dir_failed => |info| try createTempDirFailedReport(allocator, info),
            .cache_dir_unavailable => |info| try createCacheDirUnavailableReport(allocator, info),
            .relative_xdg_dir => |info| try createRelativeXdgDirReport(allocator, info.location, info.value),
            .no_platform_found => |info| try createNoPlatformFoundReport(allocator, info),
            .isolated_effects_unsupported => |info| try createIsolatedEffectsUnsupportedReport(allocator, info),
            .repl_effects_unsupported => |info| try createReplEffectsUnsupportedReport(allocator, info),
            .platform_requires_app => |info| try createPlatformRequiresAppReport(allocator, info),
            .platform_source_not_found => |info| try createPlatformSourceNotFoundReport(allocator, info),
            .missing_platform_module => |info| try createMissingPlatformModuleReport(allocator, info),
            .missing_type_in_module => |info| try createMissingTypeInModuleReport(allocator, info),
            .circular_platform_dependency => |info| try createCircularPlatformDependencyReport(allocator, info),
            .invalid_app_header => |info| try createInvalidAppHeaderReport(allocator, info),
            .build_not_supported_for_headerless => |info| try createBuildNotSupportedForHeaderlessReport(allocator, info),
            .unsupported_opt_level => |info| try createUnsupportedOptLevelReport(allocator, info),
            .wasm_maximum_memory_too_large => |info| try createWasmMaximumMemoryTooLargeReport(allocator, info),
            .compilation_failed => |info| try createCompilationFailedReport(allocator, info),
            .unreported_error => |info| try createUnreportedErrorReport(allocator, info),
            .linker_failed => |info| try createLinkerFailedReport(allocator, info),
            .percent_in_output_folder => |info| try createPercentInOutputFolderReport(allocator, info.folder, info.chosen_by),
            .undefined_compiler_symbols => |info| try createUndefinedCompilerSymbolsReport(allocator, info),
            .missing_host_symbols => |info| try createMissingHostSymbolsReport(allocator, info),
            .provided_value_too_large => |info| try createProvidedValueTooLargeReport(allocator, info),
            .dev_program_too_large => |info| try createDevProgramTooLargeReport(allocator, info),
            .wasm_engine_limit => |info| try createWasmEngineLimitReport(allocator, info),
            .wasm_exports_undefined => |info| try createWasmExportsUndefinedReport(allocator, info),
            .provides_undefined => |info| try createProvidesUndefinedReport(allocator, info),
            .wasm_symbols_undefined => |info| try createWasmSymbolsUndefinedReport(allocator, info),
            .wasm_import_conflict => |info| try createWasmImportConflictReport(allocator, info),
            .wasm_memory_layout => |info| try createWasmMemoryLayoutReport(allocator, info),
            .wasm_host_unsupported => |info| try createWasmHostUnsupportedReport(allocator, info),
            .object_compilation_failed => |info| try createObjectCompilationFailedReport(allocator, info),
            .shim_generation_failed => |info| try createShimGenerationFailedReport(allocator, info),
            .invalid_url => |info| try createInvalidUrlReport(allocator, info),
            .bump_failed => |info| try createBumpFailedReport(allocator, info),
            .download_failed => |info| try createDownloadFailedReport(allocator, info),
            .package_cache_error => |info| try createPackageCacheErrorReport(allocator, info),
            .invalid_shorthand => |info| try createInvalidShorthandReport(allocator, info),
            .shorthand_conflict => |info| try createShorthandConflictReport(allocator, info),
            .unknown_shorthand => |info| try createUnknownShorthandReport(allocator, info),
            .install_entry_corrupt => |info| try createInstallEntryCorruptReport(allocator, info),
            .install_dir_unavailable => |info| try createInstallDirUnavailableReport(allocator, info),
            .install_bundle_missing_main => |info| try createInstallBundleMissingMainReport(allocator, info),
            .install_publish_failed => |info| try createInstallPublishFailedReport(allocator, info),
            .child_process_spawn_failed => |info| try createChildProcessSpawnFailedReport(allocator, info),
            .child_process_failed => |info| try createChildProcessFailedReport(allocator, info),
            .child_process_signaled => |info| try createChildProcessSignaledReport(allocator, info),
            .child_process_wait_failed => |info| try createChildProcessWaitFailedReport(allocator, info),
            .shared_memory_failed => |info| try createSharedMemoryFailedReport(allocator, info),
            .expected_app_header => |info| try createExpectedAppHeaderReport(allocator, info),
            .expected_platform_string => |info| try createExpectedPlatformStringReport(allocator, info),
            .module_init_failed => |info| try createModuleInitFailedReport(allocator, info),
            .no_exports_found => |info| try createNoExportsFoundReport(allocator, info),
        };
    }
};

/// What Roc keeps under an XDG base directory.
pub const XdgLocation = enum {
    cache,
    install,

    /// The environment variable that names the base directory.
    pub fn envVar(self: XdgLocation) []const u8 {
        return switch (self) {
            .cache => compile.config.xdg_cache_home_env_var,
            .install => install_store.xdg_data_home_env_var,
        };
    }
};

/// Which side of a platform boundary defines a function the host calls or
/// provides.
pub const WasmHostDirection = enum {
    provided_to_host,
    hosted,
};

/// Context for file operations - helps generate better error messages
pub const FileContext = enum {
    source_file,
    platform_file,
    module_file,
    output_file,
    cache_file,
    target_file,

    pub fn description(self: FileContext) []const u8 {
        return switch (self) {
            .source_file => "source file",
            .platform_file => "platform file",
            .module_file => "module file",
            .output_file => "output file",
            .cache_file => "cache file",
            .target_file => "target file",
        };
    }
};

// Report Generation Functions

fn createInvalidArgumentsReport(allocator: Allocator, problem: cli_args.ArgProblem) Allocator.Error!Report {
    return switch (problem) {
        .missing_flag_value => |info| try createMissingFlagValueReport(allocator, info),
        .unexpected_argument => |info| try createUnexpectedArgumentReport(allocator, info),
        .unknown_flag => |info| try createUnknownFlagReport(allocator, info),
        .shorthand_requires_run => |info| try createShorthandRequiresRunReport(allocator, info),
        .invalid_flag_value => |info| try createInvalidFlagValueReport(allocator, info),
    };
}

fn createMissingFlagValueReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "No value was supplied for the {s} flag.", .{info.flag});
    defer allocator.free(headline);
    return Report.init(allocator, "Missing Flag Value", headline, .fatal, .build);
}

fn createUnexpectedArgumentReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const separator = if (info.cmd.len == 0) "" else " ";
    const headline = try std.fmt.allocPrint(allocator, "roc{s}{s} received an unexpected argument: `{s}`.", .{ separator, info.cmd, info.arg });
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Unexpected Argument", headline, .fatal, .build);

    const help_hint = try std.fmt.allocPrint(allocator, "Run `roc{s}{s} --help` to see the arguments it accepts.", .{ separator, info.cmd });
    defer allocator.free(help_hint);
    try report.document.addSuggestion(help_hint);

    return report;
}

/// Explains a dash-prefixed argument that names none of the command's flags,
/// and how to write it when it was meant for the app or as a file name.
fn createUnknownFlagReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const separator = if (info.cmd.len == 0) "" else " ";
    const flag = info.arg[0 .. std.mem.findScalar(u8, info.arg, '=') orelse info.arg.len];
    const headline = try std.fmt.allocPrint(allocator, "roc{s}{s} does not have a `{s}` flag.", .{ separator, info.cmd, flag });
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Unknown Flag", headline, .fatal, .build);

    if (info.suggestion) |suggestion| {
        try report.document.addText("Did you mean `");
        try report.document.addAnnotated(suggestion, .suggestion);
        try report.document.addText("`?");
        try report.document.addLineBreaks(2);
    }
    if (info.passes_args_to_app) {
        const app_hint = try std.fmt.allocPrint(allocator, "To pass `{s}` to the app, write it after the app's file, as in `roc{s}{s} app.roc {s}`.", .{ info.arg, separator, info.cmd, info.arg });
        defer allocator.free(app_hint);
        try report.document.addSuggestion(app_hint);
        try report.document.addLineBreak();
    }
    const path_hint = try std.fmt.allocPrint(allocator, "To use a file named `{s}`, write it as `./{s}`.", .{ info.arg, info.arg });
    defer allocator.free(path_hint);
    try report.document.addSuggestion(path_hint);
    try report.document.addLineBreak();
    const help_hint = try std.fmt.allocPrint(allocator, "Run `roc{s}{s} --help` to see the flags it accepts.", .{ separator, info.cmd });
    defer allocator.free(help_hint);
    try report.document.addSuggestion(help_hint);

    return report;
}

fn createShorthandRequiresRunReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "`{s}` looks like an installed shorthand, and running one requires the `run` subcommand.", .{info.name});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Shorthand Requires Run", headline, .fatal, .build);

    const run_hint = try std.fmt.allocPrint(allocator, "To run the installed shorthand, use: roc run {s}", .{info.name});
    defer allocator.free(run_hint);
    try report.document.addSuggestion(run_hint);
    try report.document.addLineBreak();
    const path_hint = try std.fmt.allocPrint(allocator, "If you meant a local file named `{s}`, write it as `./{s}` instead.", .{ info.name, info.name });
    defer allocator.free(path_hint);
    try report.document.addSuggestion(path_hint);

    return report;
}

fn createInvalidFlagValueReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "`{s}` is not a valid value for the {s} flag.", .{ info.value, info.flag });
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Invalid Flag Value", headline, .fatal, .build);

    switch (info.expected) {
        .stated => |sentence| try report.document.addText(sentence),
        .choices => |choices| {
            const names = try allocator.alloc([]const u8, choices.len);
            defer allocator.free(names);
            for (choices, names) |choice, *name| name.* = choice.name;

            if (try reporting.suggestion.closestCandidate(allocator, info.value, names)) |suggested| {
                try report.document.addText("Did you mean `");
                try report.document.addAnnotated(names[suggested], .suggestion);
                try report.document.addText("`?");
                const others = names.len - 1;
                if (others > 0) {
                    try report.document.addLineBreaks(2);
                    try report.document.addText(if (others == 1) "The other valid value is " else "The other valid values are ");
                    var written: usize = 0;
                    for (names, 0..) |name, index| {
                        if (index == suggested) continue;
                        if (written > 0) try report.document.addText(if (written + 1 < others) ", " else if (others == 2) " and " else ", and ");
                        try report.document.addAnnotated(name, .emphasized);
                        written += 1;
                    }
                    try report.document.addText(".");
                }
            } else {
                try report.document.addText("These are the valid values:");
                try report.document.addLineBreak();
                var width: usize = 0;
                for (names) |name| width = @max(width, name.len);
                for (choices) |choice| {
                    try report.document.addLineBreak();
                    try report.document.addText("    ");
                    try report.document.addAnnotated(choice.name, .emphasized);
                    try report.document.addSpace(@intCast(width - choice.name.len + 3));
                    try report.document.addText(choice.description);
                }
            }
        },
    }

    return report;
}

fn createFileNotFoundReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "I could not find the {s}.", .{info.context.description()});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "File Not Found", headline, .fatal, .build);

    try report.document.addText("    ");
    try report.document.addAnnotated(info.path, .path);
    try report.document.addLineBreaks(2);
    try report.document.addText("Please check that the path is correct and the file exists.");

    return report;
}

/// A report whose headline names the file at `path` and whose body names the
/// error that caused it.
fn createPathErrorNameReport(
    allocator: Allocator,
    title: []const u8,
    before: []const u8,
    path: []const u8,
    after: []const u8,
    severity: reporting.Severity,
    err_name: []const u8,
) Allocator.Error!Report {
    var report = try Report.initWithPath(allocator, title, before, path, after, severity, .build);

    try report.document.addText("Error: ");
    try report.document.addText(err_name);

    return report;
}

/// A report whose headline is formatted from `headline_fmt` and whose body
/// names the error that caused it.
fn createErrorNameReport(
    allocator: Allocator,
    title: []const u8,
    comptime headline_fmt: []const u8,
    headline_args: anytype,
    severity: reporting.Severity,
    err_name: []const u8,
) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, headline_fmt, headline_args);
    defer allocator.free(headline);
    var report = try Report.init(allocator, title, headline, severity, .build);

    try report.document.addText("Error: ");
    try report.document.addText(err_name);

    return report;
}

fn createFileReadFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    return createPathErrorNameReport(allocator, "File Read Failed", "I could not read the file ", info.path, ".", .runtime_error, @errorName(info.err));
}

fn createFileWriteFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try createPathErrorNameReport(allocator, "File Write Failed", "I could not write to the file ", info.path, ".", .runtime_error, @errorName(info.err));
    errdefer report.deinit();

    const directory_missing = switch (info.err) {
        error.FileNotFound => true,
        error.InvalidHash,
        error.AccessDenied,
        error.AmbiguousVersion,
        error.AntivirusInterference,
        error.ApiLevelQueryFailed,
        error.ArchiveWriteFailed,
        error.ImportLibraryWriteFailed,
        error.BadPathName,
        error.BrokenDocLinks,
        error.BrokenPipe,
        error.BuiltinsExtractionFailed,
        error.Canceled,
        error.CheckFailed,
        error.ChecksumFailure,
        error.CliError,
        error.CompilationFailed,
        error.ConcurrencyUnavailable,
        error.ConnectionResetByPeer,
        error.Crash,
        error.CrossDevice,
        error.DecompressionFailed,
        error.DeviceBusy,
        error.DictionaryIdFlagUnsupported,
        error.DirNotEmpty,
        error.DirectoryCreateFailed,
        error.DiskQuota,
        error.DivisionByZero,
        error.DocsFailed,
        error.DuplicateSymbol,
        error.EmptyArchive,
        error.EndOfStream,
        error.EntrypointNotFound,
        error.ExpandedSizeLimitExceeded,
        error.ExpectErr,
        error.ExpectedAppHeader,
        error.ExpectedPlatformString,
        error.FailedToCreateUniqueTempDir,
        error.FdConfigFailed,
        error.FileBusy,
        error.FileCreateFailed,
        error.FileError,
        error.FileLocksUnsupported,
        error.FileSystem,
        error.FileTooBig,
        error.FileTooLarge,
        error.FileWriteFailed,
        error.FormattingFailed,
        error.FunctionTypeMismatch,
        error.HandleInheritanceFailed,
        error.HardwareFailure,
        error.HasInternalGlobals,
        error.HashMismatch,
        error.HttpError,
        error.InputOutput,
        error.Internal,
        error.InvalidArguments,
        error.InvalidBatchScriptArg,
        error.InvalidDependency,
        error.InvalidExe,
        error.InvalidFileName,
        error.InvalidFilename,
        error.InvalidLinkingVersion,
        error.InvalidLirImage,
        error.InvalidMagic,
        error.InvalidName,
        error.InvalidPackageName,
        error.InvalidPath,
        error.InvalidProcessGroupId,
        error.InvalidProxyUrl,
        error.InvalidSection,
        error.InvalidTarHeader,
        error.InvalidTarget,
        error.InvalidUrl,
        error.InvalidUserId,
        error.InvalidUtf8,
        error.InvalidVersion,
        error.InvalidWtf8,
        error.IsDir,
        error.LLVMCompilationFailed,
        error.LLVMNotAvailable,
        error.LinkFailed,
        error.PercentInOutputFolder,
        error.LinkQuotaExceeded,
        error.LocalhostWasNotLoopback,
        error.LockViolation,
        error.MalformedBlock,
        error.MalformedFrame,
        error.MissingBundleFiles,
        error.MissingFilesDirectory,
        error.MissingLinkingSection,
        error.MissingTargetFile,
        error.MissingTargetsSection,
        error.NameTooLong,
        error.NativeCompilationFailed,
        error.NetworkError,
        error.NetworkNotFound,
        error.NoCacheDir,
        error.NoDataExtracted,
        error.NoDevice,
        error.NoHashInUrl,
        error.NoHomeDirectory,
        error.RelativeXdgCacheHome,
        error.NoPlatformSource,
        error.NoSpaceLeft,
        error.NotAnAppHeader,
        error.SourceTokenizationFailed,
        error.NotDir,
        error.NotOpenForReading,
        error.NotOpenForWriting,
        error.OSVersionDetectionFail,
        error.OperationUnsupported,
        error.OutOfMemory,
        error.Overflow,
        error.PathAlreadyExists,
        error.PathOutsideWorkspace,
        error.PermissionDenied,
        error.PipeBusy,
        error.PlatformNotSupported,
        error.ProcessAlreadyExec,
        error.ProcessCreationFailed,
        error.ProcessExitCodeFailed,
        error.ProcessFdQuotaExceeded,
        error.ProcessWaitFailed,
        error.ReadFailed,
        error.ReadOnlyFileSystem,
        error.ResolutionFailed,
        error.ResourceLimitReached,
        error.RuntimeError,
        error.SocketUnconnected,
        error.StreamTooLong,
        error.Streaming,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.TempDirCreation,
        error.TestsFailed,
        error.Timeout,
        error.TypeCheckingFailed,
        error.UnbundleFailed,
        error.UndefinedCompilerSymbols,
        error.Unexpected,
        error.UnexpectedEnd,
        error.UnexpectedEndOfStream,
        error.UnexpectedResult,
        error.UnrecognizedVolume,
        error.Unseekable,
        error.UnsupportedCrossCompilation,
        error.UnsupportedHeader,
        error.UnsupportedLirImageVersion,
        error.UnsupportedLowLevel,
        error.UnsupportedTarget,
        error.UnsupportedWatchMode,
        error.WasmOutputWriteFailed,
        error.WouldBlock,
        error.WriteFailed,
        => false,
    };
    if (directory_missing) {
        try report.document.addLineBreaks(2);
        try report.document.addText("A directory in this path does not exist. Create the missing directory and try again.");
    }

    return report;
}

fn createDirectoryCreateFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    return createPathErrorNameReport(allocator, "Directory Create Failed", "I could not create the directory ", info.path, ".", .runtime_error, @errorName(info.err));
}

fn createWasmHostParameterLimitReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.init(allocator, "Too Many Wasm Parameters", "A platform function has more wasm parameters than an engine will load.", .runtime_error, .build);

    try report.document.addText(switch (info.direction) {
        .provided_to_host => "The platform provides ",
        .hosted => "The platform's host defines ",
    });
    try report.document.addAnnotated(info.symbol, .path);
    try report.document.addText(try std.fmt.allocPrint(allocator, " with {d} wasm parameters, and WebAssembly engines reject a function with more than {d}.", .{ info.param_count, info.limit }));
    try report.document.addLineBreak();
    try report.document.addLineBreak();
    try report.document.addText("Roc passes extra arguments in memory between its own functions, but the host fixes this function's signature. Grouping arguments into a record crosses the boundary as a single parameter.");

    return report;
}

fn createArm32CodeTooLargeReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = if (info.module) |module|
        try std.fmt.allocPrint(allocator, "Module {s} has more code than arm32's branches reach.", .{module})
    else
        try allocator.dupe(u8, "This program, or one module of it, has more code than arm32's branches reach.");
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Program Too Large", headline, .fatal, .build);

    const limit = try std.fmt.allocPrint(allocator, "The limit is {d} bytes, or less when the compiler runs the code itself.", .{info.limit});
    defer allocator.free(limit);
    try report.document.addText(limit);

    return report;
}

fn createDirectoryNotFoundReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.init(allocator, "Directory Not Found", "The directory does not exist.", .runtime_error, .build);

    try report.document.addText("    ");
    try report.document.addAnnotated(info.path, .path);

    return report;
}

fn createTempDirFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    return createErrorNameReport(allocator, "Temporary Directory Failed", "I could not create a temporary directory.", .{}, .runtime_error, @errorName(info.err));
}

fn createCacheDirUnavailableReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.init(allocator, "Cache Directory Unavailable", "The cache directory is not available.", .runtime_error, .build);

    try report.document.addText("Reason: ");
    try report.document.addText(info.reason);

    return report;
}

fn createRelativeXdgDirReport(allocator: Allocator, location: XdgLocation, value: []const u8) Allocator.Error!Report {
    const title, const advice = switch (location) {
        .cache => .{ "Relative Cache Path", "Either set it to an absolute path, or unset it to use the default cache directory." },
        .install => .{ "Relative Install Path", "Either set it to an absolute path, or unset it to use the default install directory." },
    };
    const before = try std.fmt.allocPrint(allocator, "{s} must be an absolute path, but it is set to ", .{location.envVar()});
    defer allocator.free(before);
    var report = try Report.initWithPath(allocator, title, before, value, ".", .runtime_error, .build);
    errdefer report.deinit();

    try report.document.addText(advice);

    return report;
}

fn createNoPlatformFoundReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.initWithPath(allocator, "No Platform Found", "The app file ", info.app_path, " does not specify a platform.", .fatal, .build);

    try report.document.addText("Add a platform to your app header, for example:");
    try report.document.addLineBreak();
    try report.document.addCodeBlock(
        \\app [main] { pf: platform "https://..." }
    );

    return report;
}

fn createIsolatedEffectsUnsupportedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.initWithPath(allocator, "Platform Cannot Run Effectful Expects", "The platform ", info.platform_path, " does not support running `expect!` on this machine.", .fatal, .build);

    try report.document.addText("Running an `expect!` needs the platform to declare isolated inputs for the target ");
    try report.document.addAnnotated(info.target, .emphasized);
    try report.document.addText(" in the `targets` section of its header. To run only the pure `expect`s, pass `--pure=only`.");

    return report;
}

fn createReplEffectsUnsupportedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.initWithPath(allocator, "Platform Cannot Run REPL Effects", "This input performs effects, which the platform ", info.platform_path, " does not support running in `roc repl`.", .fatal, .build);

    try report.document.addText("`roc repl` runs effects in a process linked with a host the platform builds for that purpose. ");
    if (info.target) |target| {
        try report.document.addText("This platform declares no isolated inputs for the target ");
        try report.document.addAnnotated(target, .emphasized);
        try report.document.addText(" in the `targets` section of its header.");
    } else {
        try report.document.addText("This platform declares none: the `targets` section of its header has neither an `isolated` entry nor a target with `isolated_inputs`.");
    }

    return report;
}

fn createPlatformRequiresAppReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.initWithPath(allocator, "Platform Requires an App", "The platform file ", info.platform_path, " declares app requirements, so it cannot be built by itself.", .fatal, .build);

    try report.document.addText("Build an app that uses this platform, or use `roc glue` to generate its host interface.");

    return report;
}

fn createPlatformSourceNotFoundReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.init(allocator, "Platform Source Not Found", "Could not find the platform source file.", .runtime_error, .build);

    try report.document.addText("Platform path: ");
    try report.document.addAnnotated(info.platform_path, .path);
    try report.document.addLineBreaks(2);
    try report.document.addText("Searched in:");
    for (info.searched_paths) |path| {
        try report.document.addLineBreak();
        try report.document.addText("    ");
        try report.document.addAnnotated(path, .path);
    }

    return report;
}

fn createMissingPlatformModuleReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.initWithPath(allocator, "Missing Platform Module", "The platform at ", info.platform_path, ".", .runtime_error, .build);

    try report.document.addText("is missing the required module: ");
    try report.document.addAnnotated(info.module_name, .emphasized);

    return report;
}

fn createMissingTypeInModuleReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "Module {s} does not expose a type named {s}.", .{ info.module_name, info.type_name });
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Missing Type In Module", headline, .runtime_error, .build);

    try report.document.addText("Platform modules must expose a type with the same name as the module.");

    return report;
}

fn createCircularPlatformDependencyReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.init(allocator, "Circular Platform Dependency", "A circular dependency was detected in the platform modules.", .runtime_error, .build);

    for (info.module_chain) |mod| {
        try report.document.addText("    ");
        try report.document.addAnnotated(mod, .emphasized);
        try report.document.addText(" -> ");
    }
    try report.document.addText("(cycle)");

    return report;
}

fn createInvalidAppHeaderReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.initWithPath(allocator, "Invalid App Header", "The file ", info.app_path, " does not have a valid app header with a platform declaration.", .runtime_error, .build);

    try report.document.addText("Expected an app header like:");
    try report.document.addLineBreaks(2);
    try report.document.addText("    app [main] { pf: platform \"...\" }");
    try report.document.addLineBreaks(2);
    try report.document.addText("The platform package name (e.g., ");
    try report.document.addAnnotated("pf", .emphasized);
    try report.document.addText(") is used to qualify imports from the package like ");
    try report.document.addAnnotated("pf.Stdout", .emphasized);
    try report.document.addText(".");

    return report;
}

fn createBuildNotSupportedForHeaderlessReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.initWithPath(allocator, "Build Not Supported", "The file ", info.app_path, " is a headerless app, which uses a simple builtin platform.", .fatal, .build);

    try report.document.addText("designed for tutorials and cannot be compiled to a standalone executable.");
    try report.document.addLineBreaks(2);
    try report.document.addText("To run this file, use:");
    try report.document.addLineBreak();
    try report.document.addCodeBlock(
        \\roc <path>
    );
    try report.document.addLineBreak();
    try report.document.addText("To build a standalone executable, add an app header with a platform:");
    try report.document.addLineBreak();
    try report.document.addCodeBlock(
        \\app [main!] { pf: platform "https://..." }
    );

    return report;
}

fn createUnsupportedOptLevelReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The optimization mode {s} is not implemented for {s} yet.", .{ info.opt, info.command });
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Optimization Mode Not Implemented", headline, .fatal, .build);

    try report.document.addText("Use ");
    try report.document.addAnnotated("--opt=dev", .emphasized);
    try report.document.addText(" for compiled builds, or ");
    try report.document.addAnnotated("--opt=interpreter", .emphasized);
    try report.document.addText(" for interpreter builds.");

    return report;
}

fn createWasmMaximumMemoryTooLargeReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(
        allocator,
        "The {s} target's maximum memory of {d} bytes is larger than the {d} bytes its stack layout allows.",
        .{ info.target, info.maximum_memory, info.limit },
    );
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Invalid Target Configuration", headline, .fatal, .build);
    errdefer report.deinit();

    const explanation = try std.fmt.allocPrint(
        allocator,
        "The platform sets no `global_base`, so the stack starts at address 0 and a stack overflow wraps the stack pointer to just below 4 GiB, where the first write traps. Memory must stay below 4 GiB minus the {d}-byte stack for that write to trap instead of overwriting memory.",
        .{info.stack_size},
    );
    defer allocator.free(explanation);
    try report.document.addReflowingTextWithBackticks(explanation);

    return report;
}

fn createCompilationFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.initWithPath(allocator, "Compilation Failed", "Compilation of ", info.path, " failed.", .fatal, .build);

    var buf: [32]u8 = undefined;
    const count_str = std.fmt.bufPrint(&buf, "{}", .{info.error_count}) catch "?";
    try report.document.addText("Found ");
    try report.document.addAnnotated(count_str, .error_highlight);
    try report.document.addText(" error(s). See above for details.");

    return report;
}

fn createUnreportedErrorReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(
        allocator,
        "The compiler stopped with the error {s} but did not say why.",
        .{info.err_name},
    );
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Unreported Error", headline, .fatal, .build);

    try report.document.addText(
        "This is a bug in the compiler: whatever failed should have explained itself. " ++
            "Please report it at https://github.com/roc-lang/roc/issues, including the command you ran.",
    );

    return report;
}

fn createMissingHostSymbolsReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The platform's host inputs for target {s} do not define these symbols the application references.", .{info.target});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Missing Host Symbols", headline, .fatal, .build);

    for (info.symbols) |symbol| {
        try report.document.addLineBreak();
        try report.document.addText("    ");
        try report.document.addAnnotated(symbol, .emphasized);
    }
    try report.document.addLineBreaks(2);
    try report.document.addText("Every linker symbol named in the platform header's ");
    try report.document.addAnnotated("hosted", .emphasized);
    try report.document.addText(" section, plus the fixed runtime set (roc_alloc, roc_dealloc, roc_realloc, roc_dbg, roc_expect_failed, roc_crashed), must be defined by the host inputs listed in the platform's ");
    try report.document.addAnnotated("targets", .emphasized);
    try report.document.addText(" section.");

    return report;
}

fn createProvidedValueTooLargeReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The value the application provides to the host as {s} is {d} bytes, and a dev executable for target {s} keeps room for at most {d} bytes per provided value.", .{ info.symbol, info.size, info.target, info.limit });
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Provided Value Too Large", headline, .fatal, .build);
    try report.document.addLineBreaks(2);
    try report.document.addText("A dev build places each value named in the platform header's ");
    try report.document.addAnnotated("provides", .emphasized);
    try report.document.addText(" section at a fixed address the host is linked against. Build with ");
    try report.document.addAnnotated("--opt=size", .emphasized);
    try report.document.addText(" or ");
    try report.document.addAnnotated("--opt=speed", .emphasized);
    try report.document.addText(", or provide the value behind a pointer (for example in a List or a Box).");
    return report;
}

fn createDevProgramTooLargeReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The application's code and data are too large for a dev executable for target {s}, which keeps them within 2 GiB of the host.", .{info.target});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Dev Program Too Large", headline, .fatal, .build);
    try report.document.addLineBreaks(2);
    try report.document.addText("Build with ");
    try report.document.addAnnotated("--opt=size", .emphasized);
    try report.document.addText(" or ");
    try report.document.addAnnotated("--opt=speed", .emphasized);
    try report.document.addText(".");
    return report;
}

fn createWasmEngineLimitReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The wasm module for target {s} would have {d} {s}, and WebAssembly engines reject a module with more than {d}.", .{ info.target, info.count, info.what, info.limit });
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Wasm Module Too Large", headline, .fatal, .build);
    try report.document.addLineBreaks(2);
    try report.document.addText("Build with ");
    try report.document.addAnnotated("--opt=size", .emphasized);
    try report.document.addText(", whose optimizer removes and merges code, or split the program.");
    return report;
}

fn createProvidesUndefinedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The platform provides these symbols to its host for target {s}, and the errors in their definitions leave them without a value.", .{info.target});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Undefined Provided Symbols", headline, .fatal, .build);
    for (info.symbols) |symbol| {
        try report.document.addLineBreak();
        try report.document.addText("    ");
        try report.document.addAnnotated(symbol, .emphasized);
    }
    try report.document.addLineBreaks(2);
    try report.document.addText("The host cannot be linked without every name in the platform header's ");
    try report.document.addAnnotated("provides", .emphasized);
    try report.document.addText(" list.");
    return report;
}

fn createWasmExportsUndefinedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The platform's exports for target {s} name these symbols, and neither the host nor the application defines them.", .{info.target});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Undefined Wasm Exports", headline, .fatal, .build);
    for (info.symbols) |symbol| {
        try report.document.addLineBreak();
        try report.document.addText("    ");
        try report.document.addAnnotated(symbol, .emphasized);
    }
    try report.document.addLineBreaks(2);
    try report.document.addText("Every name in the platform header's ");
    try report.document.addAnnotated("exports", .emphasized);
    try report.document.addText(" list must be defined by the host inputs or provided by the application.");
    return report;
}

fn createWasmSymbolsUndefinedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The wasm program for target {s} needs these symbols, and nothing that may define them does.", .{info.target});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Undefined Wasm Symbols", headline, .fatal, .build);
    for (info.symbols) |symbol| {
        try report.document.addLineBreak();
        try report.document.addText("    ");
        try report.document.addAnnotated(symbol.name, .emphasized);
        try report.document.addText(switch (symbol.kind) {
            .data => ", a data symbol ",
            .table => ", a table ",
        });
        try report.document.addText(switch (symbol.needed_by) {
            .host => "the platform's host needs, which only a name the application provides to the host can define",
            .support => "the compiler's support code needs, which the application or the platform's host inputs must define",
            .unit => "the application needs, which the application or the platform's host inputs must define",
        });
    }
    try report.document.addLineBreaks(2);
    try report.document.addText("The host inputs are the ones listed in the platform header's ");
    try report.document.addAnnotated("targets", .emphasized);
    try report.document.addText(" section, and the names the application provides to the host are its ");
    try report.document.addAnnotated("provides", .emphasized);
    try report.document.addText(" and the data it exports.");
    return report;
}

fn createWasmImportConflictReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The wasm program for target {s} imports {s} from its embedder with two different signatures.", .{ info.target, info.symbol });
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Conflicting Wasm Imports", headline, .fatal, .build);
    try report.document.addLineBreaks(2);
    try report.document.addText("Every declaration of a function the embedder provides must agree on its parameters and results.");
    return report;
}

fn createWasmMemoryLayoutReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The wasm memory configuration for target {s} does not fit the program: {s} (needs {d}, configured {d}).", .{ info.target, info.what, info.needed, info.configured });
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Wasm Memory Configuration", headline, .fatal, .build);
    try report.document.addLineBreaks(2);
    try report.document.addText("Adjust the memory and stack settings in the platform header's ");
    try report.document.addAnnotated("targets", .emphasized);
    try report.document.addText(" section, or the --wasm-memory and --wasm-stack-size options.");
    return report;
}

fn createWasmHostUnsupportedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "A dev build cannot link the platform's wasm host for target {s}: {s}.", .{ info.target, info.reason });
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Unsupported Wasm Host", headline, .fatal, .build);
    try report.document.addLineBreaks(2);
    try report.document.addText("Build with ");
    try report.document.addAnnotated("--no-cache", .emphasized);
    try report.document.addText(", which links the host with LLD, or rebuild the host without it.");
    return report;
}

fn createUndefinedCompilerSymbolsReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The {s} link needed these symbols, which only the Roc compiler defines, and nothing defined them.", .{info.target_format});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Compiler Bug", headline, .fatal, .build);

    for (info.symbols) |symbol| {
        try report.document.addLineBreak();
        try report.document.addText("    ");
        try report.document.addAnnotated(symbol, .emphasized);
    }
    try report.document.addLineBreaks(2);
    try report.document.addText("This is a bug in the Roc compiler, not in your program. Please report it at:");
    try report.document.addLineBreak();
    try report.document.addText("  ");
    try report.document.addAnnotated("https://github.com/roc-lang/roc/issues", .emphasized);
    try report.document.addLineBreaks(2);
    try report.document.addText("Including the linker output above and the command you ran will help.");

    return report;
}

fn createLinkerFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    return createErrorNameReport(allocator, "Linker Failed", "The linker failed while building for target {s}.", .{info.target}, .fatal, @errorName(info.err));
}

fn createPercentInOutputFolderReport(allocator: Allocator, folder: []const u8, chosen_by: OutputFolderChoice) Allocator.Error!Report {
    var report = try Report.initWithPath(allocator, "Percent Sign in Folder Name", "I can't link a program into ", folder, " because the linker can't write into a folder with a % in its name.", .fatal, .build);
    errdefer report.deinit();

    switch (chosen_by) {
        .output => {
            try report.document.addText("Use ");
            try report.document.addAnnotated("--output", .emphasized);
            try report.document.addText(" to build into a folder whose path has no %. If you need this folder, run roc from inside it and give ");
            try report.document.addAnnotated("--output", .emphasized);
            try report.document.addText(" only a file name.");
        },
        .cache => {
            try report.document.addText("Roc links programs in its cache folder. Set the ");
            try report.document.addAnnotated("ROC_CACHE_DIR", .emphasized);
            try report.document.addText(" environment variable to a folder whose path has no %.");
        },
        .install => {
            try report.document.addText("Set the ");
            try report.document.addAnnotated("ROC_INSTALL_DIR", .emphasized);
            try report.document.addText(" environment variable to a folder whose path has no %.");
        },
    }
    return report;
}

fn createObjectCompilationFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    return createPathErrorNameReport(allocator, "Object Compilation Failed", "Failed to compile object file for ", info.path, ".", .runtime_error, @errorName(info.err));
}

fn createShimGenerationFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    return createErrorNameReport(allocator, "Shim Generation Failed", "Failed to generate the platform shim.", .{}, .runtime_error, @errorName(info.err));
}

fn createInvalidUrlReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The URL is invalid: {s}.", .{info.url});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Invalid URL", headline, .runtime_error, .build);

    try report.document.addText("Reason: ");
    try report.document.addText(info.reason);

    return report;
}

fn createBumpFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.init(allocator, info.title, "roc bump failed.", .runtime_error, .build);

    try report.document.addText(info.message);

    return report;
}

fn createDownloadFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const is_invalid_hash = switch (info.err) {
        error.InvalidHash => true,
        error.AccessDenied,
        error.AmbiguousVersion,
        error.AntivirusInterference,
        error.ApiLevelQueryFailed,
        error.ArchiveWriteFailed,
        error.ImportLibraryWriteFailed,
        error.BadPathName,
        error.BrokenDocLinks,
        error.BrokenPipe,
        error.BuiltinsExtractionFailed,
        error.Canceled,
        error.CheckFailed,
        error.ChecksumFailure,
        error.CliError,
        error.CompilationFailed,
        error.ConcurrencyUnavailable,
        error.ConnectionResetByPeer,
        error.Crash,
        error.CrossDevice,
        error.DecompressionFailed,
        error.DeviceBusy,
        error.DictionaryIdFlagUnsupported,
        error.DirNotEmpty,
        error.DirectoryCreateFailed,
        error.DiskQuota,
        error.DivisionByZero,
        error.DocsFailed,
        error.DuplicateSymbol,
        error.EmptyArchive,
        error.EndOfStream,
        error.EntrypointNotFound,
        error.ExpandedSizeLimitExceeded,
        error.ExpectErr,
        error.ExpectedAppHeader,
        error.ExpectedPlatformString,
        error.FailedToCreateUniqueTempDir,
        error.FdConfigFailed,
        error.FileBusy,
        error.FileCreateFailed,
        error.FileError,
        error.FileLocksUnsupported,
        error.FileNotFound,
        error.FileSystem,
        error.FileTooBig,
        error.FileTooLarge,
        error.FileWriteFailed,
        error.FormattingFailed,
        error.FunctionTypeMismatch,
        error.HandleInheritanceFailed,
        error.HardwareFailure,
        error.HasInternalGlobals,
        error.HashMismatch,
        error.HttpError,
        error.InputOutput,
        error.Internal,
        error.InvalidArguments,
        error.InvalidBatchScriptArg,
        error.InvalidDependency,
        error.InvalidExe,
        error.InvalidFileName,
        error.InvalidFilename,
        error.InvalidLinkingVersion,
        error.InvalidLirImage,
        error.InvalidMagic,
        error.InvalidName,
        error.InvalidPackageName,
        error.InvalidPath,
        error.InvalidProcessGroupId,
        error.InvalidProxyUrl,
        error.InvalidSection,
        error.InvalidTarHeader,
        error.InvalidTarget,
        error.InvalidUrl,
        error.InvalidUserId,
        error.InvalidUtf8,
        error.InvalidVersion,
        error.InvalidWtf8,
        error.IsDir,
        error.LLVMCompilationFailed,
        error.LLVMNotAvailable,
        error.LinkFailed,
        error.PercentInOutputFolder,
        error.LinkQuotaExceeded,
        error.LocalhostWasNotLoopback,
        error.LockViolation,
        error.MalformedBlock,
        error.MalformedFrame,
        error.MissingBundleFiles,
        error.MissingFilesDirectory,
        error.MissingLinkingSection,
        error.MissingTargetFile,
        error.MissingTargetsSection,
        error.NameTooLong,
        error.NativeCompilationFailed,
        error.NetworkError,
        error.NetworkNotFound,
        error.NoCacheDir,
        error.NoDataExtracted,
        error.NoDevice,
        error.NoHashInUrl,
        error.NoHomeDirectory,
        error.RelativeXdgCacheHome,
        error.NoPlatformSource,
        error.NoSpaceLeft,
        error.NotAnAppHeader,
        error.SourceTokenizationFailed,
        error.NotDir,
        error.NotOpenForReading,
        error.NotOpenForWriting,
        error.OSVersionDetectionFail,
        error.OperationUnsupported,
        error.OutOfMemory,
        error.Overflow,
        error.PathAlreadyExists,
        error.PathOutsideWorkspace,
        error.PermissionDenied,
        error.PipeBusy,
        error.PlatformNotSupported,
        error.ProcessAlreadyExec,
        error.ProcessCreationFailed,
        error.ProcessExitCodeFailed,
        error.ProcessFdQuotaExceeded,
        error.ProcessWaitFailed,
        error.ReadFailed,
        error.ReadOnlyFileSystem,
        error.ResolutionFailed,
        error.ResourceLimitReached,
        error.RuntimeError,
        error.SocketUnconnected,
        error.StreamTooLong,
        error.Streaming,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.TempDirCreation,
        error.TestsFailed,
        error.Timeout,
        error.TypeCheckingFailed,
        error.UnbundleFailed,
        error.UndefinedCompilerSymbols,
        error.Unexpected,
        error.UnexpectedEnd,
        error.UnexpectedEndOfStream,
        error.UnexpectedResult,
        error.UnrecognizedVolume,
        error.Unseekable,
        error.UnsupportedCrossCompilation,
        error.UnsupportedHeader,
        error.UnsupportedLirImageVersion,
        error.UnsupportedLowLevel,
        error.UnsupportedTarget,
        error.UnsupportedWatchMode,
        error.WasmOutputWriteFailed,
        error.WouldBlock,
        error.WriteFailed,
        => false,
    };
    const headline = if (is_invalid_hash)
        try std.fmt.allocPrint(allocator, "Error: {s}.", .{@errorName(info.err)})
    else
        try std.fmt.allocPrint(allocator, "Failed to download from {s}.", .{info.url});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Download Failed", headline, .runtime_error, .build);

    if (is_invalid_hash) {
        try report.document.addText("The url contains an invalid hash.");
        try report.document.addLineBreaks(2);

        try report.document.addText("Platform Url: ");
        try report.document.addAnnotated(info.url, .emphasized);
        try report.document.addLineBreaks(2);

        try report.document.addText("Possible Reasons: ");
        try report.document.addLineBreak();
        try report.document.addText("1. The ");
        try report.document.addAnnotated("platform was built with the old Roc", .error_highlight);
        try report.document.addText(" (Rust) compiler (alpha4 or older), instead of the new Roc (Zig) compiler. The new compiler is available at https://github.com/roc-lang/nightlies");
        try report.document.addLineBreak();
        try report.document.addText("2. The Hash portion of the URL is malformed.");

        try report.document.addLineBreaks(2);
        try report.document.addText("Tips:");
        try report.document.addLineBreak();
        try report.document.addSuggestion("1. If there is a newer version of the platform available, try updating.");
        try report.document.addLineBreak();
        try report.document.addSuggestion("2. Verify the URL and ensure it matches a valid platform release.");
        try report.document.addLineBreak();
    } else {
        try report.document.addText("Error: ");
        try report.document.addText(@errorName(info.err));
    }

    return report;
}

fn createPackageCacheErrorReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "Error with cached package {s}.", .{info.package});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Package Cache Error", headline, .runtime_error, .build);

    try report.document.addText("Reason: ");
    try report.document.addText(info.reason);

    return report;
}

fn createInvalidShorthandReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "`{s}` is not a valid shorthand name.", .{info.name});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Invalid Shorthand", headline, .runtime_error, .build);

    try report.document.addText("A shorthand starts with a lowercase letter, followed by lowercase letters, digits, or underscores. The name `roc` and Windows reserved device names such as `con` and `nul` are not allowed on any OS.");
    try report.document.addLineBreaks(2);
    try report.document.addText("For example: ");
    try report.document.addAnnotated("tokei", .emphasized);
    try report.document.addText(" or ");
    try report.document.addAnnotated("rust_glue", .emphasized);

    return report;
}

fn createShorthandConflictReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "`{s}` is already installed from a different URL.", .{info.name});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Shorthand Conflict", headline, .runtime_error, .build);

    try report.document.addText("Currently installed from:");
    try report.document.addLineBreak();
    try report.document.addText("    ");
    try report.document.addAnnotated(info.existing_url, .emphasized);
    try report.document.addLineBreaks(2);
    try report.document.addText("Requested:");
    try report.document.addLineBreak();
    try report.document.addText("    ");
    try report.document.addAnnotated(info.new_url, .emphasized);
    try report.document.addLineBreaks(2);
    try report.document.addSuggestion("The existing installation was left unchanged. To install this URL, choose a different shorthand name.");

    return report;
}

fn createUnknownShorthandReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "Nothing is installed under the name `{s}` for this compiler version.", .{info.name});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Unknown Shorthand", headline, .runtime_error, .build);

    const install_hint = try std.fmt.allocPrint(allocator, "To install something under that name, run: roc install {s} <URL>", .{info.name});
    defer allocator.free(install_hint);
    try report.document.addSuggestion(install_hint);
    try report.document.addLineBreak();
    const path_hint = try std.fmt.allocPrint(allocator, "If you meant a local file named `{s}`, write it as `./{s}`.", .{ info.name, info.name });
    defer allocator.free(path_hint);
    try report.document.addSuggestion(path_hint);

    return report;
}

fn createInstallEntryCorruptReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The installation under `{s}` is corrupt or incomplete.", .{info.name});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Corrupt Installation", headline, .runtime_error, .build);

    try report.document.addText("    ");
    try report.document.addAnnotated(info.path, .path);
    try report.document.addLineBreaks(2);
    try report.document.addText("Reason: ");
    try report.document.addText(info.reason);
    try report.document.addLineBreaks(2);
    const hint = try std.fmt.allocPrint(allocator, "Delete that directory, then reinstall with: roc install {s} <URL>", .{info.name});
    defer allocator.free(hint);
    try report.document.addSuggestion(hint);

    return report;
}

fn createInstallDirUnavailableReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.init(allocator, "Install Directory Unavailable", "I could not determine the install directory.", .runtime_error, .build);

    try report.document.addText("Reason: ");
    try report.document.addText(info.reason);
    try report.document.addLineBreaks(2);
    try report.document.addSuggestion("Set the ROC_INSTALL_DIR environment variable to choose an install directory explicitly.");

    return report;
}

fn createInstallBundleMissingMainReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "The bundle downloaded from {s} has no main.roc at its root.", .{info.url});
    defer allocator.free(headline);
    var report = try Report.init(allocator, "Invalid Bundle", headline, .runtime_error, .build);

    try report.document.addText("I looked for:");
    try report.document.addLineBreak();
    try report.document.addText("    ");
    try report.document.addAnnotated(info.searched_path, .path);
    try report.document.addLineBreaks(2);
    try report.document.addText("Installable bundles must contain a main.roc at the archive root.");

    return report;
}

fn createInstallPublishFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    return createErrorNameReport(allocator, "Install Publish Failed", "I could not publish the completed installation for `{s}`.", .{info.name}, .runtime_error, @errorName(info.err));
}

fn createChildProcessSpawnFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    return createErrorNameReport(allocator, "Process Spawn Failed", "Failed to start process: {s}.", .{info.command}, .runtime_error, @errorName(info.err));
}

fn createChildProcessFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "Process {s} exited with code {d}.", .{ info.command, info.exit_code });
    defer allocator.free(headline);
    const report = try Report.init(allocator, "Process Failed", headline, .runtime_error, .build);

    return report;
}

fn createChildProcessSignaledReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    const headline = try std.fmt.allocPrint(allocator, "Process {s} was terminated by signal {d}.", .{ info.command, info.signal });
    defer allocator.free(headline);
    const report = try Report.init(allocator, "Process Signaled", headline, .runtime_error, .build);

    return report;
}

fn createChildProcessWaitFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    return createErrorNameReport(allocator, "Process Wait Failed", "Failed to wait for process {s}.", .{info.command}, .runtime_error, @errorName(info.err));
}

fn createSharedMemoryFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    return createErrorNameReport(allocator, "Shared Memory Failed", "Shared memory operation '{s}' failed.", .{info.operation}, .runtime_error, @errorName(info.err));
}

fn createExpectedAppHeaderReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.initWithPath(allocator, "Expected App Header", "Expected an app header in ", info.path, ".", .runtime_error, .build);

    try report.document.addText("but found: ");
    try report.document.addAnnotated(info.found, .emphasized);
    try report.document.addLineBreaks(2);
    try report.document.addText("An app header looks like:");
    try report.document.addLineBreaks(2);
    try report.document.addCodeBlock(
        \\app [main!] { pf: platform "..." }
    );
    try report.document.addLineBreaks(2);
    try report.document.addText("Tip: Maybe you wanted to run ");
    try report.document.addAnnotated("roc test", .emphasized);
    try report.document.addText(" or ");
    try report.document.addAnnotated("roc check", .emphasized);
    try report.document.addText("?");

    return report;
}

fn createExpectedPlatformStringReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.initWithPath(allocator, "Expected Platform String", "Expected a platform string in the app header of ", info.path, ".", .runtime_error, .build);

    try report.document.addText("Example:");
    try report.document.addLineBreak();
    try report.document.addCodeBlock(
        \\app [main] { pf: platform "path/to/platform" }
    );

    return report;
}

fn createModuleInitFailedReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    return createPathErrorNameReport(allocator, "Module Initialization Failed", "Failed to initialize module ", info.path, ".", .runtime_error, @errorName(info.err));
}

fn createNoExportsFoundReport(allocator: Allocator, info: anytype) Allocator.Error!Report {
    var report = try Report.initWithPath(allocator, "No Exports Found", "No exports were found in ", info.path, ".", .runtime_error, .build);

    try report.document.addText("Ensure the module exports at least one definition.");

    return report;
}

// Tests

test "file_not_found generates correct report" {
    const allocator = std.testing.allocator;

    const problem = CliProblem{ .file_not_found = .{
        .path = "app.roc",
        .context = .source_file,
    } };

    var report = try problem.toReport(allocator);
    defer report.deinit();

    try std.testing.expectEqualStrings("File Not Found", report.title);
    try std.testing.expectEqual(Severity.fatal, report.severity);
}

test "compilation_failed generates correct report" {
    const allocator = std.testing.allocator;

    const problem = CliProblem{ .compilation_failed = .{
        .path = "app.roc",
        .error_count = 3,
    } };

    var report = try problem.toReport(allocator);
    defer report.deinit();

    try std.testing.expectEqualStrings("Compilation Failed", report.title);
    try std.testing.expectEqual(Severity.fatal, report.severity);
}

test "unsupported_opt_level generates correct report" {
    const allocator = std.testing.allocator;

    const problem = CliProblem{ .unsupported_opt_level = .{
        .command = "roc build",
        .opt = "size",
    } };

    var report = try problem.toReport(allocator);
    defer report.deinit();

    try std.testing.expectEqualStrings("Optimization Mode Not Implemented", report.title);
    try std.testing.expectEqual(Severity.fatal, report.severity);
}

test "no_platform_found generates correct report" {
    const allocator = std.testing.allocator;

    const problem = CliProblem{ .no_platform_found = .{
        .app_path = "app.roc",
    } };

    var report = try problem.toReport(allocator);
    defer report.deinit();

    try std.testing.expectEqualStrings("No Platform Found", report.title);
    try std.testing.expectEqual(Severity.fatal, report.severity);
}

test "platform_requires_app generates correct report" {
    const allocator = std.testing.allocator;

    const problem = CliProblem{ .platform_requires_app = .{
        .platform_path = "platform.roc",
    } };

    var report = try problem.toReport(allocator);
    defer report.deinit();

    try std.testing.expectEqualStrings("Platform Requires an App", report.title);
    try std.testing.expectEqual(Severity.fatal, report.severity);
}

test "severity returns correct values" {
    try std.testing.expectEqual(
        Severity.fatal,
        (CliProblem{ .file_not_found = .{ .path = "" } }).severity(),
    );
    try std.testing.expectEqual(
        Severity.runtime_error,
        (CliProblem{ .file_read_failed = .{ .path = "", .err = error.OutOfMemory } }).severity(),
    );
}

test "percent_in_output_folder names the setting that chose the folder" {
    const allocator = std.testing.allocator;
    const settings = [_]struct { OutputFolderChoice, []const u8 }{
        .{ .output, "--output" },
        .{ .cache, "ROC_CACHE_DIR" },
        .{ .install, "ROC_INSTALL_DIR" },
    };
    for (settings) |setting| {
        const rendered = try renderPlainForTest(.{ .percent_in_output_folder = .{ .folder = "p%c", .chosen_by = setting[0] } });
        defer allocator.free(rendered);
        try std.testing.expect(std.mem.find(u8, rendered, "p%c") != null);
        try std.testing.expect(std.mem.find(u8, rendered, setting[1]) != null);
    }
}

fn renderPlainForTest(problem: CliProblem) (Allocator.Error || error{WriteFailed})![]u8 {
    const allocator = std.testing.allocator;
    var report = try problem.toReport(allocator);
    defer report.deinit();
    var writer: std.Io.Writer.Allocating = .init(allocator);
    defer writer.deinit();
    try reporting.renderReportToPlain(&report, &writer.writer, reporting.ReportingConfig.initForTesting());
    return writer.toOwnedSlice();
}

const test_opt_choices = [_]cli_args.Choice{
    .{ .name = "dev", .description = "native dev backend, fast compilation" },
    .{ .name = "interpreter", .description = "interpreted, no code generation" },
    .{ .name = "speed", .description = "LLVM, optimized for execution speed" },
    .{ .name = "size", .description = "LLVM, optimized for binary size" },
};

test "arm32_code_too_large names the module that alone is over the limit" {
    const module = try renderPlainForTest(.{ .arm32_code_too_large = .{ .module = "Big", .limit = 100 } });
    defer std.testing.allocator.free(module);
    try std.testing.expectEqualStrings(
        \\── ✗ program too large ─────────────────────────────────────────────────────────
        \\
        \\Module Big has more code than arm32's branches reach.
        \\
        \\The limit is 100 bytes, or less when the compiler runs the code itself.
        \\
        \\
    , module);

    const program = try renderPlainForTest(.{ .arm32_code_too_large = .{ .module = null, .limit = 100 } });
    defer std.testing.allocator.free(program);
    try std.testing.expect(std.mem.find(u8, program, "This program, or one module of it, has more code than arm32's branches reach.") != null);
}

test "invalid_flag_value lists every valid value when none is close" {
    const rendered = try renderPlainForTest(.{ .invalid_arguments = .{ .invalid_flag_value = .{
        .flag = "--opt",
        .value = "less_nice",
        .expected = .{ .choices = &test_opt_choices },
    } } });
    defer std.testing.allocator.free(rendered);
    try std.testing.expectEqualStrings(
        \\── ✗ invalid flag value ────────────────────────────────────────────────────────
        \\
        \\`less_nice` is not a valid value for the --opt flag.
        \\
        \\These are the valid values:
        \\
        \\    dev           native dev backend, fast compilation
        \\    interpreter   interpreted, no code generation
        \\    speed         LLVM, optimized for execution speed
        \\    size          LLVM, optimized for binary size
        \\
        \\
    , rendered);
}

test "invalid_flag_value suggests the closest valid value" {
    const rendered = try renderPlainForTest(.{ .invalid_arguments = .{ .invalid_flag_value = .{
        .flag = "--opt",
        .value = "sped",
        .expected = .{ .choices = &test_opt_choices },
    } } });
    defer std.testing.allocator.free(rendered);
    try std.testing.expectEqualStrings(
        \\── ✗ invalid flag value ────────────────────────────────────────────────────────
        \\
        \\`sped` is not a valid value for the --opt flag.
        \\
        \\Did you mean `speed`?
        \\
        \\The other valid values are dev, interpreter, and size.
        \\
        \\
    , rendered);
}

test "invalid_flag_value names the one other value of a two-value flag" {
    const choices = [_]cli_args.Choice{
        .{ .name = "yes", .description = "lambda-set specialization (the --opt=speed default)" },
        .{ .name = "no", .description = "boxy lowering (the default otherwise)" },
    };
    const rendered = try renderPlainForTest(.{
        .invalid_arguments = .{
            .invalid_flag_value = .{
                .flag = "--specialize",
                // spellchecker:ignore-next-line
                .value = "yse",
                .expected = .{ .choices = &choices },
            },
        },
    });
    defer std.testing.allocator.free(rendered);
    try std.testing.expect(std.mem.find(u8, rendered, "Did you mean `yes`?\n\nThe other valid value is no.\n") != null);
}

test "invalid_flag_value states what a free-form value must be" {
    const rendered = try renderPlainForTest(.{ .invalid_arguments = .{ .invalid_flag_value = .{
        .flag = "--jobs",
        .value = "abc",
        .expected = .{ .stated = "The value must be a positive integer." },
    } } });
    defer std.testing.allocator.free(rendered);
    try std.testing.expectEqualStrings(
        \\── ✗ invalid flag value ────────────────────────────────────────────────────────
        \\
        \\`abc` is not a valid value for the --jobs flag.
        \\
        \\The value must be a positive integer.
        \\
        \\
    , rendered);
}

test "unexpected_argument names the command and points at its help" {
    const rendered = try renderPlainForTest(.{ .invalid_arguments = .{ .unexpected_argument = .{ .cmd = "check", .arg = "--bogus" } } });
    defer std.testing.allocator.free(rendered);
    try std.testing.expect(std.mem.find(u8, rendered, "roc check received an unexpected argument: `--bogus`") != null);
    try std.testing.expect(std.mem.find(u8, rendered, "Run `roc check --help`") != null);

    const bare = try renderPlainForTest(.{ .invalid_arguments = .{ .unexpected_argument = .{ .cmd = "", .arg = "x" } } });
    defer std.testing.allocator.free(bare);
    try std.testing.expect(std.mem.find(u8, bare, "roc received an unexpected argument: `x`") != null);
    try std.testing.expect(std.mem.find(u8, bare, "Run `roc --help`") != null);
}

test "relative_xdg_dir names the variable, its value and what it must be" {
    const allocator = std.testing.allocator;

    const cache = try renderPlainForTest(.{ .relative_xdg_dir = .{ .location = .cache, .value = "relcache" } });
    defer allocator.free(cache);
    try std.testing.expect(std.mem.find(u8, cache, "relative cache path") != null);
    try std.testing.expect(std.mem.find(u8, cache, "XDG_CACHE_HOME must be an absolute path, but it is set to relcache.") != null);

    const install = try renderPlainForTest(.{ .relative_xdg_dir = .{ .location = .install, .value = "reldata" } });
    defer allocator.free(install);
    try std.testing.expect(std.mem.find(u8, install, "relative install path") != null);
    try std.testing.expect(std.mem.find(u8, install, "XDG_DATA_HOME must be an absolute path, but it is set to reldata.") != null);
}

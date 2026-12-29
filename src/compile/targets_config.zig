//! Target link configuration types for platform headers.
//!
//! These types represent the `targets:` section of a platform header,
//! which specifies what files to link for each supported target.
//!
//! Moved from `src/cli/target.zig` to the compile layer so that
//! `parseHeaderDeps()` can extract TargetsConfig during header parsing,
//! eliminating redundant re-parsing in CLI commands.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const builtins = @import("builtins");
const check = @import("check");
const CoreCtx = @import("ctx").CoreCtx;
const parse = @import("parse");
const reporting = @import("reporting");
const roc_target = @import("roc_target");

const Allocator = std.mem.Allocator;
const Ident = base.Ident;
const RocTarget = roc_target.RocTarget;
const wasm_memory = roc_target.wasm_memory;
const checked = check.CheckedArtifact;

/// Individual link item from a targets section.
/// Can be a file path (relative to files/ directory) or a special identifier.
pub const LinkItem = union(enum) {
    /// A file path (string literal in the source).
    /// Path is relative to the targets/<target>/ directory.
    file_path: []const u8,

    /// The compiled Roc application.
    app,

    /// Windows GUI subsystem flag (/subsystem:windows).
    win_gui,
};

/// How a wasm target obtains linear memory.
pub const WasmImportMemory = enum {
    no,
    uninitialized,
    zeroed,

    pub fn importsMemory(self: WasmImportMemory) bool {
        return self != .no;
    }

    pub fn importedMemoryIsZeroed(self: WasmImportMemory) bool {
        return self == .zeroed;
    }

    pub fn fromTagName(name: []const u8) ?WasmImportMemory {
        if (std.mem.eql(u8, name, "No")) return .no;
        if (std.mem.eql(u8, name, "Uninitialized")) return .uninitialized;
        if (std.mem.eql(u8, name, "Zeroed")) return .zeroed;
        return null;
    }
};

/// Optional wasm-specific settings from a target record in a platform header.
pub const WasmTargetConfig = struct {
    /// Final host-visible function exports. Null records an omitted field while
    /// parsing; linked wasm targets reject it before compilation. An explicit
    /// empty slice exports no functions.
    exports: ?[]const []const u8 = null,
    /// The embedder's stack-overflow diagnosis and recovery ABI.
    export_stack: bool = true,
    import_memory: WasmImportMemory = .no,
    minimum_memory: ?u64 = null,
    maximum_memory: ?u64 = null,
    initial_stack_size: ?u64 = null,
    global_base: ?u32 = null,
    export_stack_ident: ?[]const u8 = null,
    import_memory_ident: ?[]const u8 = null,
    minimum_memory_ident: ?[]const u8 = null,
    maximum_memory_ident: ?[]const u8 = null,
    initial_stack_size_ident: ?[]const u8 = null,
    global_base_ident: ?[]const u8 = null,

    /// Whether the host owns the addresses below `global_base`, so the stack
    /// sits above static data and compiled code checks its bounds. Known from
    /// the header alone, before a `global_base` naming a constant resolves.
    pub fn reservesLowMemory(self: WasmTargetConfig) bool {
        return self.global_base != null or self.global_base_ident != null;
    }

    pub fn stackExportNames(cpu: roc_target.CpuLevel) []const []const u8 {
        const symbols = builtins.shim_symbols;
        return switch (cpu) {
            .v1 => &.{ "__stack_low", "__stack_high", symbols.roc_wasm_stack_pointer, symbols.roc_wasm_set_stack_pointer },
            .default => &.{ "__stack_pointer", "__stack_low", "__stack_high" },
        };
    }

    fn explicitlyExportsStack(self: WasmTargetConfig, target: RocTarget) bool {
        for (self.exports orelse return false) |name| {
            // On MVP the pointer itself is not even a legal export.
            if (std.mem.eql(u8, name, "__stack_pointer")) return true;
            for (stackExportNames(target.cpuLevel())) |stack_name| {
                if (std.mem.eql(u8, name, stack_name)) return true;
            }
        }
        return false;
    }

    fn deinit(self: WasmTargetConfig, allocator: Allocator) void {
        if (self.exports) |exports| {
            for (exports) |name| allocator.free(name);
            allocator.free(exports);
        }
        if (self.export_stack_ident) |ident| allocator.free(ident);
        if (self.import_memory_ident) |ident| allocator.free(ident);
        if (self.minimum_memory_ident) |ident| allocator.free(ident);
        if (self.maximum_memory_ident) |ident| allocator.free(ident);
        if (self.initial_stack_size_ident) |ident| allocator.free(ident);
        if (self.global_base_ident) |ident| allocator.free(ident);
    }
};

fn exportStackFromTag(name: []const u8) ?bool {
    if (std.mem.eql(u8, name, "Yes")) return true;
    if (std.mem.eql(u8, name, "No")) return false;
    return null;
}

/// Reason an identifier-backed target config field could not be resolved.
pub const TargetConfigResolveReason = enum {
    missing_top_level_value,
    not_constant,
    unevaluated_constant,
    unimplemented_declaration,
    expected_export_stack,
    stack_export_conflict,
    expected_import_memory,
    expected_unsigned_integer,
    integer_out_of_range,
    expected_positive_integer,
    invalid_memory_size,
    invalid_stack_size,

    pub fn message(self: TargetConfigResolveReason) []const u8 {
        return switch (self) {
            .missing_top_level_value => "does not name a top-level value in the platform module",
            .not_constant => "names a function, but target configuration requires a constant",
            .unevaluated_constant => "does not have a stored compile-time constant value",
            .unimplemented_declaration => "has a type annotation but no implementation",
            .expected_export_stack => "must resolve to Yes or No",
            .stack_export_conflict => "resolves to No while `exports` explicitly requests stack recovery symbols",
            .expected_import_memory => "must resolve to Zeroed, Uninitialized, or No",
            .expected_unsigned_integer => "must resolve to a non-negative whole number",
            .integer_out_of_range => "resolves to a number outside the supported range",
            .expected_positive_integer => "must resolve to a whole number greater than 0",
            .invalid_memory_size => "must resolve to " ++ comptime sizeRuleText(wasm_memory.memory_size),
            .invalid_stack_size => "must resolve to " ++ comptime sizeRuleText(wasm_memory.stack_size),
        };
    }
};

/// The sizes `rule` accepts, as the end of a sentence saying what a size must be.
fn sizeRuleText(comptime rule: wasm_memory.SizeRule) []const u8 {
    return std.fmt.comptimePrint("a multiple of {d} between {d} and {d}", .{ rule.multiple_of, rule.min, rule.max });
}

/// What an unsigned wasm config field's value must be beyond fitting its type.
const UnsignedRequirement = enum {
    /// Greater than 0.
    positive,
    /// A size `wasm_memory.memory_size` accepts.
    memory_size,
    /// A size `wasm_memory.stack_size` accepts.
    stack_size,

    fn accepts(self: UnsignedRequirement, value: u64) bool {
        return switch (self) {
            .positive => value > 0,
            .memory_size => wasm_memory.memory_size.accepts(value),
            .stack_size => wasm_memory.stack_size.accepts(value),
        };
    }

    fn entryProblem(self: UnsignedRequirement) TargetEntryProblem {
        return switch (self) {
            .positive => .expected_positive_integer,
            .memory_size => .invalid_memory_size,
            .stack_size => .invalid_stack_size,
        };
    }

    fn resolveReason(self: UnsignedRequirement) TargetConfigResolveReason {
        return switch (self) {
            .positive => .expected_positive_integer,
            .memory_size => .invalid_memory_size,
            .stack_size => .invalid_stack_size,
        };
    }
};

/// Context for reporting an invalid identifier-backed target config field.
pub const TargetConfigResolveDiagnostic = struct {
    target: RocTarget,
    output: OutputKind,
    field_name: []const u8,
    ident_name: []const u8,
    reason: TargetConfigResolveReason,
};

/// Which header string a rejected target path came from.
pub const TargetPathField = enum {
    inputs_dir,
    input_file,
};

/// Why a target path string cannot stay inside the platform directory.
pub const TargetPathProblem = enum {
    absolute,
    windows_prefix,
    parent_component,

    pub fn message(self: TargetPathProblem) []const u8 {
        return switch (self) {
            .absolute => "is an absolute path",
            .windows_prefix => "starts with a drive letter or network share prefix",
            .parent_component => "contains a `..` component",
        };
    }

    /// Classify a header path string, returning null when it is a plain
    /// relative path that stays inside the directory it is joined onto.
    /// Both `/` and `\` count as separators so the answer is the same on
    /// every host, whichever OS later resolves the joined path.
    pub fn of(path: []const u8) ?TargetPathProblem {
        if (path.len >= 2 and isPathSeparator(path[0]) and isPathSeparator(path[1])) return .windows_prefix;
        if (path.len >= 1 and isPathSeparator(path[0])) return .absolute;
        if (path.len >= 2 and std.ascii.isAlphabetic(path[0]) and path[1] == ':') return .windows_prefix;

        var components = std.mem.tokenizeAny(u8, path, "/\\");
        while (components.next()) |component| {
            if (std.mem.eql(u8, component, "..")) return .parent_component;
        }
        return null;
    }

    fn isPathSeparator(byte: u8) bool {
        return byte == '/' or byte == '\\';
    }
};

/// A target path string in a platform header that `fromAST` rejected.
pub const InvalidTargetPathDiagnostic = struct {
    field: TargetPathField,
    problem: TargetPathProblem,
    /// The path as written, borrowed from the AST's source.
    path: []const u8,
    /// Source region of the path's string contents.
    region: base.Region,

    /// Build a report that points at the rejected string in the platform
    /// source. `env` must be the environment the AST was parsed from, with
    /// its line starts calculated.
    pub fn toReport(
        self: InvalidTargetPathDiagnostic,
        allocator: Allocator,
        env: *const base.CommonEnv,
        filename: []const u8,
    ) Allocator.Error!reporting.Report {
        const field_description = switch (self.field) {
            .inputs_dir => "The `inputs_dir`",
            .input_file => "This target input file",
        };
        const headline = try std.fmt.allocPrint(
            allocator,
            "{s} path `{s}` {s}.",
            .{ field_description, self.path, self.problem.message() },
        );
        defer allocator.free(headline);

        var report = try reporting.Report.init(allocator, "Invalid Target Path", headline, .runtime_error, .source);
        errdefer report.deinit();
        try report.document.addReflowingTextWithBackticks(
            "Paths in a platform's `targets` section must be relative paths that stay inside the platform directory, so they cannot be absolute, start with a drive letter or network share, or contain `..` components.",
        );
        const region_info = base.RegionInfo.position(env.source, env.line_starts.items(), self.region.start.offset, self.region.end.offset) catch {
            return report;
        };
        try report.document.addLineBreak();
        try report.document.addLineBreak();
        const owned_filename = try report.addOwnedString(filename);
        try report.addSourceContext(region_info, owned_filename, env.source, env.line_starts.items());
        return report;
    }
};

/// A field of a target entry's config record. Some fields have a second
/// accepted spelling; both name the same field.
pub const TargetConfigField = enum {
    inputs,
    isolated_inputs,
    output,
    exports,
    export_stack,
    import_memory,
    minimum_memory,
    maximum_memory,
    initial_stack_size,
    global_base,

    pub fn fromName(name: []const u8) ?TargetConfigField {
        const spellings = [_]struct { []const u8, TargetConfigField }{
            .{ "inputs", .inputs },
            .{ "isolated_inputs", .isolated_inputs },
            .{ "output", .output },
            .{ "exports", .exports },
            .{ "export_stack", .export_stack },
            .{ "import_memory", .import_memory },
            .{ "minimum_memory", .minimum_memory },
            .{ "initial_memory", .minimum_memory },
            .{ "maximum_memory", .maximum_memory },
            .{ "max_memory", .maximum_memory },
            .{ "initial_stack_size", .initial_stack_size },
            .{ "stack_size", .initial_stack_size },
            .{ "global_base", .global_base },
        };
        for (spellings) |spelling| {
            if (std.mem.eql(u8, name, spelling[0])) return spelling[1];
        }
        return null;
    }

    /// Whether the field configures a wasm module, and so belongs only on a
    /// wasm target.
    pub fn wasmOnly(self: TargetConfigField) bool {
        return switch (self) {
            .inputs, .isolated_inputs, .output => false,
            .exports, .export_stack, .import_memory, .minimum_memory, .maximum_memory, .initial_stack_size, .global_base => true,
        };
    }
};

/// Why a target entry's config record was rejected.
pub const TargetEntryProblem = enum {
    unknown_field,
    duplicate_field,
    wasm_only_field,
    unknown_input,
    expected_input_files,
    expected_output_kind,
    expected_export_names,
    expected_export_stack,
    stack_export_conflict,
    expected_import_memory,
    expected_unsigned_integer,
    integer_out_of_range,
    expected_positive_integer,
    invalid_memory_size,
    invalid_stack_size,
};

/// A target entry config field in a platform header that `fromAST` rejected.
pub const InvalidTargetEntryDiagnostic = struct {
    problem: TargetEntryProblem,
    target: RocTarget,
    /// The field name as written, or for `unknown_input` the input as
    /// written; borrowed from the AST's source.
    field_name: []const u8,
    /// Source region of `field_name`.
    region: base.Region,

    /// Build a report that points at the rejected field in the platform
    /// source. `env` must be the environment the AST was parsed from, with
    /// its line starts calculated.
    pub fn toReport(
        self: InvalidTargetEntryDiagnostic,
        allocator: Allocator,
        env: *const base.CommonEnv,
        filename: []const u8,
    ) Allocator.Error!reporting.Report {
        const target_name = @tagName(self.target);
        const headline = switch (self.problem) {
            .unknown_field => try std.fmt.allocPrint(allocator, "The {s} target has a field named `{s}`, which is not a target configuration field.", .{ target_name, self.field_name }),
            .duplicate_field => try std.fmt.allocPrint(allocator, "The {s} target sets `{s}` more than once.", .{ target_name, self.field_name }),
            .wasm_only_field => try std.fmt.allocPrint(allocator, "The {s} target sets `{s}`, which only applies to WebAssembly targets.", .{ target_name, self.field_name }),
            .unknown_input => try std.fmt.allocPrint(allocator, "The {s} target's inputs include `{s}`, which is not a known input.", .{ target_name, self.field_name }),
            .expected_input_files => try std.fmt.allocPrint(allocator, "The {s} target's `{s}` must be a list of input files.", .{ target_name, self.field_name }),
            .expected_output_kind => try std.fmt.allocPrint(allocator, "The {s} target's `{s}` must be `Exe`, `Archive`, or `Shared`.", .{ target_name, self.field_name }),
            .expected_export_names => try std.fmt.allocPrint(allocator, "The {s} target's `{s}` must be a list of function names written as strings.", .{ target_name, self.field_name }),
            .expected_export_stack => try std.fmt.allocPrint(allocator, "The {s} target's `{s}` must be `Yes`, `No`, or the name of a top-level constant.", .{ target_name, self.field_name }),
            .stack_export_conflict => try std.fmt.allocPrint(allocator, "The {s} target sets `export_stack: No` but explicitly requests stack recovery symbols in `exports`.", .{target_name}),
            .expected_import_memory => try std.fmt.allocPrint(allocator, "The {s} target's `{s}` must be `Zeroed`, `Uninitialized`, `No`, or the name of a top-level constant.", .{ target_name, self.field_name }),
            .expected_unsigned_integer => try std.fmt.allocPrint(allocator, "The {s} target's `{s}` must be a non-negative whole number or the name of a top-level constant.", .{ target_name, self.field_name }),
            .integer_out_of_range => try std.fmt.allocPrint(allocator, "The {s} target's `{s}` is outside the supported range.", .{ target_name, self.field_name }),
            .expected_positive_integer => try std.fmt.allocPrint(allocator, "The {s} target's `{s}` must be greater than 0.", .{ target_name, self.field_name }),
            .invalid_memory_size => try std.fmt.allocPrint(allocator, "The {s} target's `{s}` must be " ++ comptime sizeRuleText(wasm_memory.memory_size) ++ ".", .{ target_name, self.field_name }),
            .invalid_stack_size => try std.fmt.allocPrint(allocator, "The {s} target's `{s}` must be " ++ comptime sizeRuleText(wasm_memory.stack_size) ++ ".", .{ target_name, self.field_name }),
        };
        defer allocator.free(headline);

        var report = try reporting.Report.init(allocator, "Invalid Target Configuration", headline, .runtime_error, .source);
        errdefer report.deinit();
        switch (self.problem) {
            .unknown_field => try report.document.addReflowingTextWithBackticks(
                "A target's fields are `inputs`, `isolated_inputs`, and `output`, and on WebAssembly targets also `exports`, `export_stack`, `import_memory`, `minimum_memory`, `maximum_memory`, `initial_stack_size`, and `global_base`.",
            ),
            .unknown_input => try report.document.addReflowingTextWithBackticks(
                "Each input is a file path string, `app` for the compiled application, or `win_gui`.",
            ),
            .duplicate_field,
            .wasm_only_field,
            .expected_input_files,
            .expected_output_kind,
            .expected_export_names,
            .expected_export_stack,
            .stack_export_conflict,
            .expected_import_memory,
            .expected_unsigned_integer,
            .integer_out_of_range,
            => {},
            .expected_positive_integer => try report.document.addReflowingTextWithBackticks(
                "Every address below `global_base` belongs to the host. A platform whose host reserves no low memory leaves `global_base` out.",
            ),
            .invalid_memory_size => try report.document.addReflowingTextWithBackticks(
                "WebAssembly memory is sized in 65536-byte pages, and has to be smaller than 4 GiB so that the address of its end fits in a 32-bit pointer. Leaving `minimum_memory` out sizes memory to fit the program, and leaving `maximum_memory` out lets memory grow as large as the layout allows.",
            ),
            .invalid_stack_size => try report.document.addReflowingTextWithBackticks(
                "The stack pointer stays 16-byte aligned, and the stack has to fit in WebAssembly's 4 GiB of memory. Leaving `initial_stack_size` out gives the default stack.",
            ),
        }
        const region_info = base.RegionInfo.position(env.source, env.line_starts.items(), self.region.start.offset, self.region.end.offset) catch {
            return report;
        };
        try report.document.addLineBreak();
        try report.document.addLineBreak();
        const owned_filename = try report.addOwnedString(filename);
        try report.addSourceContext(region_info, owned_filename, env.source, env.line_starts.items());
        return report;
    }
};

/// Why the `isolated` record of a targets section was rejected.
pub const IsolatedSubstitutionProblem = enum {
    expected_file_name,
    duplicate_file,
    replaces_no_input,
    replaced_by_itself,
};

/// An entry of a targets section's `isolated` record that `fromAST` rejected.
pub const InvalidIsolatedSubstitutionDiagnostic = struct {
    problem: IsolatedSubstitutionProblem,
    /// The replaced input file as written, borrowed from the AST's source.
    file_name: []const u8,
    /// Source region of `file_name`.
    region: base.Region,

    /// Build a report that points at the rejected entry in the platform
    /// source. `env` must be the environment the AST was parsed from, with
    /// its line starts calculated.
    pub fn toReport(
        self: InvalidIsolatedSubstitutionDiagnostic,
        allocator: Allocator,
        env: *const base.CommonEnv,
        filename: []const u8,
    ) Allocator.Error!reporting.Report {
        const headline = switch (self.problem) {
            .expected_file_name => try std.fmt.allocPrint(allocator, "The `isolated` entry for `{s}` must name its replacement file as a string.", .{self.file_name}),
            .duplicate_file => try std.fmt.allocPrint(allocator, "The `isolated` record replaces `{s}` more than once.", .{self.file_name}),
            .replaces_no_input => try std.fmt.allocPrint(allocator, "The `isolated` record replaces `{s}`, but no target lists that file in its `inputs`.", .{self.file_name}),
            .replaced_by_itself => try std.fmt.allocPrint(allocator, "The `isolated` record replaces `{s}` with itself.", .{self.file_name}),
        };
        defer allocator.free(headline);

        var report = try reporting.Report.init(allocator, "Invalid Isolated Inputs", headline, .runtime_error, .source);
        errdefer report.deinit();
        try report.document.addReflowingTextWithBackticks(
            "A `targets` section's `isolated` record says how a target's link inputs differ when `roc test` runs an `expect!` without the platform's ordinary entrypoint: each entry names one of the files in a target's `inputs` and the file that replaces it. A target supports isolated effects when an entry replaces one of its inputs, or when it lists its own `isolated_inputs`.",
        );
        const region_info = base.RegionInfo.position(env.source, env.line_starts.items(), self.region.start.offset, self.region.end.offset) catch {
            return report;
        };
        try report.document.addLineBreak();
        try report.document.addLineBreak();
        const owned_filename = try report.addOwnedString(filename);
        try report.addSourceContext(region_info, owned_filename, env.source, env.line_starts.items());
        return report;
    }
};

/// What `fromAST` rejected in a platform header's targets section.
pub const TargetsConfigDiagnostic = union(enum) {
    path: InvalidTargetPathDiagnostic,
    entry: InvalidTargetEntryDiagnostic,
    isolated: InvalidIsolatedSubstitutionDiagnostic,

    pub fn toReport(
        self: TargetsConfigDiagnostic,
        allocator: Allocator,
        env: *const base.CommonEnv,
        filename: []const u8,
    ) Allocator.Error!reporting.Report {
        return switch (self) {
            .path => |diagnostic| diagnostic.toReport(allocator, env, filename),
            .entry => |diagnostic| diagnostic.toReport(allocator, env, filename),
            .isolated => |diagnostic| diagnostic.toReport(allocator, env, filename),
        };
    }
};

/// Link specification for a single target.
/// Contains the artifact kind and the ordered list of items to link for this target.
pub const TargetLinkSpec = struct {
    target: RocTarget,
    output: OutputKind,
    items: []const LinkItem,
    /// The inputs of the target's isolated-effects link, which is always an
    /// executable that `roc test` runs an `expect!` in: the target's
    /// own `isolated_inputs`, or else `items` with the section's `isolated`
    /// replacements applied. Null when the target has neither, and so does
    /// not support isolated effects.
    isolated_items: ?[]const LinkItem = null,
    wasm: ?WasmTargetConfig = null,

    /// The spec of the target's isolated-effects link, or null when the
    /// target does not support isolated effects.
    pub fn isolated(self: TargetLinkSpec) ?TargetLinkSpec {
        return .{
            .target = self.target,
            .output = .exe,
            .items = self.isolated_items orelse return null,
        };
    }

    /// Whether this target links any input file from the inputs directory.
    pub fn hasDeclaredTargetFiles(self: TargetLinkSpec) bool {
        for (self.items) |item| {
            switch (item) {
                .file_path => return true,
                .app, .win_gui => {},
            }
        }
        return false;
    }
};

fn freeLinkItems(allocator: Allocator, items: []const LinkItem) void {
    for (items) |item| switch (item) {
        .file_path => |fp| allocator.free(fp),
        .app, .win_gui => {},
    };
    allocator.free(items);
}

fn freeLinkSpec(allocator: Allocator, spec: TargetLinkSpec) void {
    if (spec.wasm) |wasm| wasm.deinit(allocator);
    freeLinkItems(allocator, spec.items);
    if (spec.isolated_items) |items| freeLinkItems(allocator, items);
}

/// Kind of artifact a target entry produces.
pub const OutputKind = enum {
    /// Linked executable. For wasm32, a command module (has an entry).
    exe,
    /// A static archive (.a, .lib) of the declared host inputs and the
    /// compiled app, with input archives flattened in.
    archive,
    /// Shared library (.so, .dylib, .dll). For wasm32, a reactor module
    /// (no entry, the provides entrypoints exported).
    shared,

    /// Parse an output kind from its header tag spelling (Exe, Archive, Shared).
    pub fn fromTagName(name: []const u8) ?OutputKind {
        if (std.mem.eql(u8, name, "Exe")) return .exe;
        if (std.mem.eql(u8, name, "Archive")) return .archive;
        if (std.mem.eql(u8, name, "Shared")) return .shared;
        return null;
    }
};

/// Join relative paths from a platform header's `targets` section onto
/// `base_dir`, spelled the way this host's filesystem expects: each component
/// is joined with the native separator, and empty and `.` components are
/// dropped. Headers separate components with `/` on every host. A Windows
/// verbatim path (`\\?\C:\...`) takes every character literally, so a `/`
/// or a `.` component left in it would name a file that does not exist.
pub fn joinHeaderPaths(allocator: Allocator, base_dir: []const u8, header_paths: []const []const u8) Allocator.Error![]u8 {
    const separators = if (builtin.os.tag == .windows) "/\\" else "/";
    var joined = std.ArrayList(u8).empty;
    errdefer joined.deinit(allocator);
    try joined.appendSlice(allocator, base_dir);
    for (header_paths) |header_path| {
        var components = std.mem.tokenizeAny(u8, header_path, separators);
        while (components.next()) |component| {
            if (std.mem.eql(u8, component, ".")) continue;
            if (joined.items.len > 0 and !std.fs.path.isSep(joined.items[joined.items.len - 1])) {
                try joined.append(allocator, std.fs.path.sep);
            }
            try joined.appendSlice(allocator, component);
        }
    }
    return joined.toOwnedSlice(allocator);
}

/// Complete targets configuration from a platform header.
pub const TargetsConfig = struct {
    /// Base directory for target-specific input files (e.g., "targets/").
    inputs_dir: ?[]const u8,

    /// Per-target specifications (in priority order). Each target appears at most once.
    targets: []const TargetLinkSpec,

    /// Free all owned memory. Call this when the TargetsConfig is no longer needed,
    /// but only if it was created via `fromAST()` (which dupes all strings).
    /// Do NOT call this on TargetsConfig values created with comptime/static data.
    pub fn deinit(self: TargetsConfig, allocator: Allocator) void {
        if (self.inputs_dir) |fd| allocator.free(fd);
        for (self.targets) |spec| freeLinkSpec(allocator, spec);
        allocator.free(self.targets);
    }

    /// Get the link spec for a specific target.
    pub fn getLinkSpec(self: TargetsConfig, target: RocTarget) ?TargetLinkSpec {
        for (self.targets) |spec| {
            if (spec.target == target) {
                return spec;
            }
        }
        return null;
    }

    /// Whether any target has an isolated-effects link (design.md
    /// "Isolated Effects").
    pub fn supportsIsolatedEffects(self: TargetsConfig) bool {
        for (self.getSupportedTargets()) |spec| {
            if (spec.isolated() != null) return true;
        }
        return false;
    }

    /// Get all supported targets.
    pub fn getSupportedTargets(self: TargetsConfig) []const TargetLinkSpec {
        return self.targets;
    }

    pub fn resolveCheckedConstants(
        self: TargetsConfig,
        allocator: Allocator,
        checked_module: *const checked.CheckedModuleArtifact,
        diagnostic: *TargetConfigResolveDiagnostic,
    ) error{TargetConfigInvalid}!void {
        try resolveLinkTypeCheckedConstants(allocator, checked_module, @constCast(self.targets), diagnostic);
    }

    /// The inputs directory as the header spells it, or `targets` when the
    /// header leaves it out. Join it onto a platform directory with
    /// `joinHeaderPaths`.
    pub fn inputsDir(self: TargetsConfig) []const u8 {
        return self.inputs_dir orelse "targets";
    }

    pub fn validateDeclaredTargetFilesExist(
        self: TargetsConfig,
        allocator: Allocator,
        filesystem: CoreCtx,
        platform_dir: []const u8,
        target: RocTarget,
    ) Allocator.Error!TargetFileValidation {
        const spec = self.getLinkSpec(target) orelse return .{ .issues = &.{} };
        return self.validateLinkSpecFilesExist(allocator, filesystem, platform_dir, spec);
    }

    /// Check that every file `spec` declares exists under this section's
    /// inputs directory. `spec` is one of this section's link specs, or the
    /// isolated-effects spec of one (`TargetLinkSpec.isolated`).
    pub fn validateLinkSpecFilesExist(
        self: TargetsConfig,
        allocator: Allocator,
        filesystem: CoreCtx,
        platform_dir: []const u8,
        spec: TargetLinkSpec,
    ) Allocator.Error!TargetFileValidation {
        var issues = std.ArrayList(TargetFileValidationIssue).empty;
        errdefer {
            for (issues.items) |issue| issue.deinit(allocator);
            issues.deinit(allocator);
        }

        if (!spec.hasDeclaredTargetFiles()) return .{ .issues = try issues.toOwnedSlice(allocator) };

        const inputs_dir = self.inputsDir();
        const inputs_dir_path = try joinHeaderPaths(allocator, platform_dir, &.{inputs_dir});
        var inputs_dir_path_owned = true;
        defer if (inputs_dir_path_owned) allocator.free(inputs_dir_path);

        if (!filesystem.fileExists(inputs_dir_path)) {
            try issues.append(allocator, .{
                .missing_inputs_directory = .{
                    .inputs_dir = inputs_dir,
                    .expected_path = inputs_dir_path,
                },
            });
            inputs_dir_path_owned = false;
            return .{ .issues = try issues.toOwnedSlice(allocator) };
        }

        const target_name = @tagName(spec.target);
        for (spec.items) |item| {
            switch (item) {
                .file_path => |path| {
                    const full_path = try joinHeaderPaths(allocator, platform_dir, &.{ inputs_dir, target_name, path });
                    var full_path_owned = true;
                    defer if (full_path_owned) allocator.free(full_path);

                    if (!filesystem.fileExists(full_path)) {
                        try issues.append(allocator, .{
                            .missing_target_file = .{
                                .target = spec.target,
                                .output = spec.output,
                                .file_path = path,
                                .expected_full_path = full_path,
                            },
                        });
                        full_path_owned = false;
                    }
                },
                .app, .win_gui => {},
            }
        }

        return .{ .issues = try issues.toOwnedSlice(allocator) };
    }

    /// Create a TargetsConfig from a parsed AST.
    /// Returns null if the platform header has no targets section. An explicit
    /// empty `targets: {}` section returns a hostless config with zero targets.
    /// All string values are duped with the provided allocator, so the
    /// returned TargetsConfig owns its memory and is independent of the AST.
    /// Returns error.InvalidTargetConfig, describing what it rejected in
    /// `diagnostic`, when `inputs_dir` or a target input file is not a
    /// relative path that stays inside the platform directory, or when a
    /// target's config record has a field or value `parseTargetConfig`
    /// rejects.
    pub fn fromAST(
        allocator: Allocator,
        ast: anytype,
        diagnostic: *TargetsConfigDiagnostic,
    ) (Allocator.Error || error{InvalidTargetConfig})!?TargetsConfig {
        const NodeStore = parse.NodeStore;

        const store: *const NodeStore = &ast.store;

        // Get the file node first, then get the header from it
        const file = store.getFile();
        const header = store.getHeader(file.header);

        // Only platform headers have targets
        if (header != .platform) return null;
        const platform = header.platform;

        // If no targets section, return null
        const targets_section_idx = platform.targets orelse return null;
        const targets_section = store.getTargetsSection(targets_section_idx);

        // Extract inputs_dir from string literal token (StringPart token)
        // Dupe the string so we own the memory
        if (targets_section.inputs_dir) |tok_idx| {
            try checkTargetPath(ast, tok_idx, .inputs_dir, diagnostic);
        }
        const inputs_dir: ?[]const u8 = if (targets_section.inputs_dir) |tok_idx|
            try allocator.dupe(u8, ast.resolve(tok_idx))
        else
            null;
        errdefer if (inputs_dir) |fd| allocator.free(fd);

        const target_specs = try parseTargetSpecs(allocator, store, ast, targets_section.entries, diagnostic);
        errdefer freeTargetSpecs(allocator, target_specs);

        return TargetsConfig{
            .inputs_dir = inputs_dir,
            .targets = target_specs,
        };
    }

    fn checkTargetPath(
        ast: anytype,
        tok: parse.tokenize.Token.Idx,
        field: TargetPathField,
        diagnostic: *TargetsConfigDiagnostic,
    ) error{InvalidTargetConfig}!void {
        const path = ast.resolve(tok);
        const problem = TargetPathProblem.of(path) orelse return;
        diagnostic.* = .{ .path = .{
            .field = field,
            .problem = problem,
            .path = path,
            .region = ast.tokens.resolve(tok),
        } };
        return error.InvalidTargetConfig;
    }

    fn appendTargetFiles(
        allocator: Allocator,
        store: *const parse.NodeStore,
        ast: anytype,
        target: RocTarget,
        files: parse.AST.TargetFile.Span,
        link_items: *std.array_list.Managed(LinkItem),
        diagnostic: *TargetsConfigDiagnostic,
    ) (Allocator.Error || error{InvalidTargetConfig})!void {
        const file_indices = store.targetFileSlice(files);
        for (file_indices) |file_idx| {
            const target_file = store.getTargetFile(file_idx);

            switch (target_file) {
                .string_literal => |maybe_tok| {
                    if (maybe_tok) |tok| try checkTargetPath(ast, tok, .input_file, diagnostic);
                    const path = if (maybe_tok) |tok| ast.resolve(tok) else "";
                    try link_items.append(.{ .file_path = try allocator.dupe(u8, path) });
                },
                .special_ident => |tok| {
                    const ident = ast.resolve(tok);
                    if (std.mem.eql(u8, ident, "app")) {
                        try link_items.append(.app);
                    } else if (std.mem.eql(u8, ident, "win_gui")) {
                        try link_items.append(.win_gui);
                    } else {
                        diagnostic.* = .{ .entry = .{
                            .problem = .unknown_input,
                            .target = target,
                            .field_name = ident,
                            .region = ast.tokens.resolve(tok),
                        } };
                        return error.InvalidTargetConfig;
                    }
                },
                // The parser has already reported a malformed input.
                .malformed => continue,
            }
        }
    }

    fn storeIdent(
        allocator: Allocator,
        ast: anytype,
        ident: parse.tokenize.Token.Idx,
        field: *?[]const u8,
    ) Allocator.Error!void {
        if (field.*) |old_ident| allocator.free(old_ident);
        field.* = try allocator.dupe(u8, ast.resolve(ident));
    }

    const ParsedUnsigned = union(enum) {
        value: u64,
        out_of_range,
        not_unsigned,
    };

    fn parseUnsignedToken(allocator: Allocator, ast: anytype, tok: parse.tokenize.Token.Idx) Allocator.Error!ParsedUnsigned {
        const raw = ast.resolve(tok);
        var compact = try std.array_list.Managed(u8).initCapacity(allocator, raw.len);
        defer compact.deinit();
        for (raw) |byte| {
            if (byte != '_') compact.appendAssumeCapacity(byte);
        }
        if (compact.items.len > 0 and compact.items[0] == '-') return .not_unsigned;
        const parsed = std.fmt.parseInt(u64, compact.items, 0) catch |err| return switch (err) {
            error.Overflow => .out_of_range,
            error.InvalidCharacter => .not_unsigned,
        };
        return .{ .value = parsed };
    }

    /// The names in a wasm `exports` list, or null when an item is not a
    /// non-empty string literal.
    fn parseWasmExports(
        allocator: Allocator,
        store: *const parse.NodeStore,
        ast: anytype,
        values: parse.AST.TargetConfigValue.Span,
    ) Allocator.Error!?[]const []const u8 {
        var exports = std.array_list.Managed([]const u8).init(allocator);
        defer {
            for (exports.items) |name| allocator.free(name);
            exports.deinit();
        }

        for (store.targetConfigValueSlice(values)) |value_idx| {
            const value = store.getTargetConfigValue(value_idx);
            if (value != .string_literal) return null;
            const name = value.string_literal orelse return null;
            try exports.append(try allocator.dupe(u8, ast.resolve(name)));
        }
        return try exports.toOwnedSlice();
    }

    /// The output kind and wasm settings one target entry's config record
    /// declares.
    const ParsedTargetConfig = struct {
        output: OutputKind,
        wasm: ?WasmTargetConfig,
        /// The target's own `isolated_inputs`, when it lists them.
        isolated_items: ?[]const LinkItem,
    };

    /// Parse one target entry's config record. Every field must be a known
    /// field given at most once, wasm settings may only appear on a wasm
    /// target, and every value must have its field's shape; anything else is
    /// reported in `diagnostic` rather than ignored, because linking without
    /// a setting the platform wrote would silently change its output.
    fn parseTargetConfig(
        allocator: Allocator,
        store: *const parse.NodeStore,
        ast: anytype,
        target: RocTarget,
        config_idx: parse.AST.TargetConfig.Idx,
        link_items: *std.array_list.Managed(LinkItem),
        diagnostic: *TargetsConfigDiagnostic,
    ) (Allocator.Error || error{InvalidTargetConfig})!ParsedTargetConfig {
        const config = store.getTargetConfig(config_idx);
        const entries = store.targetConfigEntrySlice(config.entries);
        var output: OutputKind = .exe;
        var wasm = WasmTargetConfig{};
        errdefer wasm.deinit(allocator);
        var isolated_items: ?[]const LinkItem = null;
        errdefer if (isolated_items) |items| freeLinkItems(allocator, items);
        var seen: std.EnumSet(TargetConfigField) = .empty;
        var export_stack_region: base.Region = undefined;

        for (entries) |entry_idx| {
            const entry = store.getTargetConfigEntry(entry_idx);
            const name = ast.resolve(entry.name);
            const value = store.getTargetConfigValue(entry.value);
            const reject = struct {
                fn at(
                    diag: *TargetsConfigDiagnostic,
                    problem: TargetEntryProblem,
                    target_tag: RocTarget,
                    field_name: []const u8,
                    region: base.Region,
                ) error{InvalidTargetConfig} {
                    diag.* = .{ .entry = .{ .problem = problem, .target = target_tag, .field_name = field_name, .region = region } };
                    return error.InvalidTargetConfig;
                }
            }.at;
            const name_region = ast.tokens.resolve(entry.name);

            const field = TargetConfigField.fromName(name) orelse
                return reject(diagnostic, .unknown_field, target, name, name_region);
            if (seen.contains(field)) return reject(diagnostic, .duplicate_field, target, name, name_region);
            seen.insert(field);
            if (field.wasmOnly() and target.toCpuArch() != .wasm32) {
                return reject(diagnostic, .wasm_only_field, target, name, name_region);
            }
            // The parser has already reported a malformed value.
            if (value == .malformed) continue;

            switch (field) {
                .inputs => {
                    if (value != .files) return reject(diagnostic, .expected_input_files, target, name, name_region);
                    try appendTargetFiles(allocator, store, ast, target, value.files, link_items, diagnostic);
                },
                .isolated_inputs => {
                    if (value != .files) return reject(diagnostic, .expected_input_files, target, name, name_region);
                    var items = std.array_list.Managed(LinkItem).init(allocator);
                    errdefer {
                        for (items.items) |item| switch (item) {
                            .file_path => |fp| allocator.free(fp),
                            .app, .win_gui => {},
                        };
                        items.deinit();
                    }
                    try appendTargetFiles(allocator, store, ast, target, value.files, &items, diagnostic);
                    isolated_items = try items.toOwnedSlice();
                },
                .output => {
                    if (value != .tag_literal) return reject(diagnostic, .expected_output_kind, target, name, name_region);
                    output = OutputKind.fromTagName(ast.resolve(value.tag_literal)) orelse
                        return reject(diagnostic, .expected_output_kind, target, name, name_region);
                },
                .exports => {
                    if (value != .list) return reject(diagnostic, .expected_export_names, target, name, name_region);
                    wasm.exports = try parseWasmExports(allocator, store, ast, value.list) orelse
                        return reject(diagnostic, .expected_export_names, target, name, name_region);
                },
                .export_stack => {
                    export_stack_region = name_region;
                    switch (value) {
                        .tag_literal => |tag| wasm.export_stack = exportStackFromTag(ast.resolve(tag)) orelse
                            return reject(diagnostic, .expected_export_stack, target, name, name_region),
                        .ident => |ident| try storeIdent(allocator, ast, ident, &wasm.export_stack_ident),
                        .int_literal, .string_literal, .list, .files, .malformed => return reject(diagnostic, .expected_export_stack, target, name, name_region),
                    }
                },
                .import_memory => switch (value) {
                    .tag_literal => |tag| wasm.import_memory = WasmImportMemory.fromTagName(ast.resolve(tag)) orelse
                        return reject(diagnostic, .expected_import_memory, target, name, name_region),
                    .ident => |ident| try storeIdent(allocator, ast, ident, &wasm.import_memory_ident),
                    .int_literal, .string_literal, .list, .files, .malformed => return reject(diagnostic, .expected_import_memory, target, name, name_region),
                },
                .minimum_memory => try parseUnsignedField(u64, .memory_size, allocator, ast, value, &wasm.minimum_memory, &wasm.minimum_memory_ident, target, name, name_region, diagnostic),
                .maximum_memory => try parseUnsignedField(u64, .memory_size, allocator, ast, value, &wasm.maximum_memory, &wasm.maximum_memory_ident, target, name, name_region, diagnostic),
                .initial_stack_size => try parseUnsignedField(u64, .stack_size, allocator, ast, value, &wasm.initial_stack_size, &wasm.initial_stack_size_ident, target, name, name_region, diagnostic),
                .global_base => try parseUnsignedField(u32, .positive, allocator, ast, value, &wasm.global_base, &wasm.global_base_ident, target, name, name_region, diagnostic),
            }
        }

        if (!wasm.export_stack and wasm.explicitlyExportsStack(target)) {
            diagnostic.* = .{ .entry = .{ .problem = .stack_export_conflict, .target = target, .field_name = "export_stack", .region = export_stack_region } };
            return error.InvalidTargetConfig;
        }
        var has_wasm_config = false;
        var fields = seen.iterator();
        while (fields.next()) |field| has_wasm_config = has_wasm_config or field.wasmOnly();
        return .{ .output = output, .wasm = if (has_wasm_config) wasm else null, .isolated_items = isolated_items };
    }

    /// Store an unsigned wasm setting written as a literal that fits in `T`,
    /// or the top-level identifier that will supply it after checking.
    fn parseUnsignedField(
        comptime T: type,
        requirement: UnsignedRequirement,
        allocator: Allocator,
        ast: anytype,
        value: parse.AST.TargetConfigValue,
        out: *?T,
        ident_slot: *?[]const u8,
        target: RocTarget,
        field_name: []const u8,
        region: base.Region,
        diagnostic: *TargetsConfigDiagnostic,
    ) (Allocator.Error || error{InvalidTargetConfig})!void {
        const problem: TargetEntryProblem = switch (value) {
            .ident => |ident| return storeIdent(allocator, ast, ident, ident_slot),
            .int_literal => |tok| switch (try parseUnsignedToken(allocator, ast, tok)) {
                .value => |parsed| if (std.math.cast(T, parsed)) |narrowed| problem: {
                    if (!requirement.accepts(narrowed)) break :problem requirement.entryProblem();
                    out.* = narrowed;
                    return;
                } else .integer_out_of_range,
                .out_of_range => .integer_out_of_range,
                .not_unsigned => .expected_unsigned_integer,
            },
            .string_literal, .tag_literal, .list, .files, .malformed => .expected_unsigned_integer,
        };
        diagnostic.* = .{ .entry = .{ .problem = problem, .target = target, .field_name = field_name, .region = region } };
        return error.InvalidTargetConfig;
    }

    /// Parse per-target specs from the targets section entries.
    fn parseTargetSpecs(
        allocator: Allocator,
        store: *const parse.NodeStore,
        ast: anytype,
        entries: parse.AST.TargetEntry.Span,
        diagnostic: *TargetsConfigDiagnostic,
    ) (Allocator.Error || error{InvalidTargetConfig})![]const TargetLinkSpec {
        const entry_indices = store.targetEntrySlice(entries);

        var specs = std.array_list.Managed(TargetLinkSpec).init(allocator);
        errdefer {
            for (specs.items) |spec| freeLinkSpec(allocator, spec);
            specs.deinit();
        }

        // The section's `isolated` record, in source order.
        var substitutions = std.array_list.Managed(IsolatedSubstitution).init(allocator);
        defer substitutions.deinit();

        for (entry_indices) |entry_idx| {
            const entry = store.getTargetEntry(entry_idx);

            // Parse target name from token
            const target_name = ast.resolve(entry.target);
            if (std.mem.eql(u8, target_name, parse.AST.TargetsSection.isolated_entry_name)) {
                try appendIsolatedSubstitutions(store, ast, entry.config, &substitutions, diagnostic);
                continue;
            }
            const target = RocTarget.fromString(target_name) orelse continue; // Skip unknown targets

            var link_items = std.array_list.Managed(LinkItem).init(allocator);
            errdefer {
                for (link_items.items) |item| switch (item) {
                    .file_path => |fp| allocator.free(fp),
                    .app, .win_gui => {},
                };
                link_items.deinit();
            }

            const parsed = try parseTargetConfig(allocator, store, ast, target, entry.config, &link_items, diagnostic);
            errdefer if (parsed.wasm) |wasm| wasm.deinit(allocator);
            errdefer if (parsed.isolated_items) |items| freeLinkItems(allocator, items);

            try specs.append(.{
                .target = target,
                .output = parsed.output,
                .items = try link_items.toOwnedSlice(),
                .isolated_items = parsed.isolated_items,
                .wasm = parsed.wasm,
            });
        }

        try applyIsolatedSubstitutions(allocator, specs.items, substitutions.items, diagnostic);
        return try specs.toOwnedSlice();
    }

    /// One entry of a targets section's `isolated` record. Both names are
    /// borrowed from the AST's source.
    const IsolatedSubstitution = struct {
        from: []const u8,
        to: []const u8,
        /// Source region of `from`.
        region: base.Region,
    };

    /// Read the entries of a targets section's `isolated` record.
    fn appendIsolatedSubstitutions(
        store: *const parse.NodeStore,
        ast: anytype,
        config_idx: parse.AST.TargetConfig.Idx,
        substitutions: *std.array_list.Managed(IsolatedSubstitution),
        diagnostic: *TargetsConfigDiagnostic,
    ) (Allocator.Error || error{InvalidTargetConfig})!void {
        const config = store.getTargetConfig(config_idx);
        for (store.targetConfigEntrySlice(config.entries)) |entry_idx| {
            const entry = store.getTargetConfigEntry(entry_idx);
            const value = store.getTargetConfigValue(entry.value);
            // The parser has already reported a malformed value.
            if (value == .malformed) continue;
            const from = ast.resolve(entry.name);
            const region = ast.tokens.resolve(entry.name);
            const reject = struct {
                fn at(diag: *TargetsConfigDiagnostic, problem: IsolatedSubstitutionProblem, file_name: []const u8, at_region: base.Region) error{InvalidTargetConfig} {
                    diag.* = .{ .isolated = .{ .problem = problem, .file_name = file_name, .region = at_region } };
                    return error.InvalidTargetConfig;
                }
            }.at;
            const to_tok = switch (value) {
                .string_literal => |maybe_tok| maybe_tok orelse return reject(diagnostic, .expected_file_name, from, region),
                .int_literal, .tag_literal, .ident, .list, .files, .malformed => return reject(diagnostic, .expected_file_name, from, region),
            };
            try checkTargetPath(ast, entry.name, .input_file, diagnostic);
            try checkTargetPath(ast, to_tok, .input_file, diagnostic);
            const to = ast.resolve(to_tok);
            if (std.mem.eql(u8, from, to)) return reject(diagnostic, .replaced_by_itself, from, region);
            for (substitutions.items) |earlier| {
                if (std.mem.eql(u8, earlier.from, from)) return reject(diagnostic, .duplicate_file, from, region);
            }
            try substitutions.append(.{ .from = from, .to = to, .region = region });
        }
    }

    /// Give every target without `isolated_inputs` of its own the isolated
    /// inputs the section's `isolated` record describes for it: its inputs
    /// with each replaced file exchanged for its replacement, when the record
    /// replaces at least one of them. Every entry of the record must replace
    /// an input of at least one such target, so a misspelled file name is
    /// reported instead of leaving a target without isolated effects.
    fn applyIsolatedSubstitutions(
        allocator: Allocator,
        specs: []TargetLinkSpec,
        substitutions: []const IsolatedSubstitution,
        diagnostic: *TargetsConfigDiagnostic,
    ) (Allocator.Error || error{InvalidTargetConfig})!void {
        if (substitutions.len == 0) return;
        const used = try allocator.alloc(bool, substitutions.len);
        defer allocator.free(used);
        @memset(used, false);

        for (specs) |*spec| {
            if (spec.isolated_items != null) continue;
            var replaces_any = false;
            for (spec.items) |item| switch (item) {
                .file_path => |path| for (substitutions, used) |substitution, *was_used| {
                    if (!std.mem.eql(u8, substitution.from, path)) continue;
                    was_used.* = true;
                    replaces_any = true;
                },
                .app, .win_gui => {},
            };
            if (!replaces_any) continue;

            var items = try std.array_list.Managed(LinkItem).initCapacity(allocator, spec.items.len);
            errdefer {
                for (items.items) |item| switch (item) {
                    .file_path => |fp| allocator.free(fp),
                    .app, .win_gui => {},
                };
                items.deinit();
            }
            for (spec.items) |item| switch (item) {
                .file_path => |path| {
                    const replacement = for (substitutions) |substitution| {
                        if (std.mem.eql(u8, substitution.from, path)) break substitution.to;
                    } else path;
                    items.appendAssumeCapacity(.{ .file_path = try allocator.dupe(u8, replacement) });
                },
                .app, .win_gui => items.appendAssumeCapacity(item),
            };
            spec.isolated_items = try items.toOwnedSlice();
        }

        for (substitutions, used) |substitution, was_used| {
            if (was_used) continue;
            diagnostic.* = .{ .isolated = .{ .problem = .replaces_no_input, .file_name = substitution.from, .region = substitution.region } };
            return error.InvalidTargetConfig;
        }
    }

    /// Free target specs allocated by parseTargetSpecs.
    fn freeTargetSpecs(allocator: Allocator, specs: []const TargetLinkSpec) void {
        for (specs) |spec| freeLinkSpec(allocator, spec);
        allocator.free(specs);
    }
};

/// Result of checking that every declared target file exists on disk.
pub const TargetFileValidation = struct {
    issues: []TargetFileValidationIssue,

    pub fn deinit(self: TargetFileValidation, allocator: Allocator) void {
        for (self.issues) |issue| issue.deinit(allocator);
        allocator.free(self.issues);
    }

    pub fn hasErrors(self: TargetFileValidation) bool {
        return self.issues.len > 0;
    }

    pub fn hasMissingInputsDirectory(self: TargetFileValidation) bool {
        for (self.issues) |issue| {
            switch (issue) {
                .missing_inputs_directory => return true,
                .missing_target_file => {},
            }
        }
        return false;
    }
};

/// A file-system issue found while validating declared target files.
pub const TargetFileValidationIssue = union(enum) {
    missing_inputs_directory: struct {
        inputs_dir: []const u8,
        expected_path: []const u8,
    },
    missing_target_file: struct {
        target: RocTarget,
        output: OutputKind,
        file_path: []const u8,
        expected_full_path: []const u8,
    },

    fn deinit(self: TargetFileValidationIssue, allocator: Allocator) void {
        switch (self) {
            .missing_inputs_directory => |issue| allocator.free(issue.expected_path),
            .missing_target_file => |issue| allocator.free(issue.expected_full_path),
        }
    }
};

fn resolveLinkTypeCheckedConstants(
    allocator: Allocator,
    checked_module: *const checked.CheckedModuleArtifact,
    specs: []TargetLinkSpec,
    diagnostic: *TargetConfigResolveDiagnostic,
) error{TargetConfigInvalid}!void {
    for (specs) |*spec| {
        var wasm = spec.wasm orelse continue;
        resolveWasmCheckedConstants(allocator, checked_module, spec.target, spec.output, &wasm, diagnostic) catch |err| {
            spec.wasm = wasm;
            return err;
        };
        spec.wasm = wasm;
    }
}

fn resolveWasmCheckedConstants(
    allocator: Allocator,
    checked_module: *const checked.CheckedModuleArtifact,
    target: RocTarget,
    output: OutputKind,
    wasm: *WasmTargetConfig,
    diagnostic: *TargetConfigResolveDiagnostic,
) error{TargetConfigInvalid}!void {
    if (wasm.export_stack_ident) |ident| {
        const tag = try resolveWasmTag(checked_module, target, output, "export_stack", ident, .expected_export_stack, diagnostic);
        wasm.export_stack = exportStackFromTag(tag) orelse return error.TargetConfigInvalid;
        if (!wasm.export_stack and wasm.explicitlyExportsStack(target)) {
            diagnostic.reason = .stack_export_conflict;
            return error.TargetConfigInvalid;
        }
        allocator.free(ident);
        wasm.export_stack_ident = null;
    }
    if (wasm.import_memory_ident) |ident| {
        const tag = try resolveWasmTag(checked_module, target, output, "import_memory", ident, .expected_import_memory, diagnostic);
        wasm.import_memory = WasmImportMemory.fromTagName(tag) orelse return error.TargetConfigInvalid;
        allocator.free(ident);
        wasm.import_memory_ident = null;
    }
    try resolveWasmUnsignedField(u64, allocator, checked_module, target, output, "minimum_memory", .memory_size, &wasm.minimum_memory, &wasm.minimum_memory_ident, diagnostic);
    try resolveWasmUnsignedField(u64, allocator, checked_module, target, output, "maximum_memory", .memory_size, &wasm.maximum_memory, &wasm.maximum_memory_ident, diagnostic);
    try resolveWasmUnsignedField(u64, allocator, checked_module, target, output, "initial_stack_size", .stack_size, &wasm.initial_stack_size, &wasm.initial_stack_size_ident, diagnostic);
    try resolveWasmUnsignedField(u32, allocator, checked_module, target, output, "global_base", .positive, &wasm.global_base, &wasm.global_base_ident, diagnostic);
}

fn resolveWasmTag(
    checked_module: *const checked.CheckedModuleArtifact,
    target: RocTarget,
    output: OutputKind,
    field_name: []const u8,
    ident: []const u8,
    expected: TargetConfigResolveReason,
    diagnostic: *TargetConfigResolveDiagnostic,
) error{TargetConfigInvalid}![]const u8 {
    diagnostic.* = .{ .target = target, .output = output, .field_name = field_name, .ident_name = ident, .reason = expected };
    const node = topLevelConstNode(checked_module, ident, &diagnostic.reason) orelse return error.TargetConfigInvalid;
    return constWasmTag(checked_module, node) orelse error.TargetConfigInvalid;
}

/// Resolves an unsigned wasm config field named by `ident_slot` to a value
/// that fits in `T` and meets `requirement`.
fn resolveWasmUnsignedField(
    comptime T: type,
    allocator: Allocator,
    checked_module: *const checked.CheckedModuleArtifact,
    target: RocTarget,
    output: OutputKind,
    field_name: []const u8,
    requirement: UnsignedRequirement,
    out: *?T,
    ident_slot: *?[]const u8,
    diagnostic: *TargetConfigResolveDiagnostic,
) error{TargetConfigInvalid}!void {
    const ident = ident_slot.* orelse return;
    var reason: TargetConfigResolveReason = .expected_unsigned_integer;
    const node = topLevelConstNode(checked_module, ident, &reason) orelse {
        diagnostic.* = .{ .target = target, .output = output, .field_name = field_name, .ident_name = ident, .reason = reason };
        return error.TargetConfigInvalid;
    };
    const value = constUnsigned(checked_module, node, &reason) orelse {
        diagnostic.* = .{ .target = target, .output = output, .field_name = field_name, .ident_name = ident, .reason = reason };
        return error.TargetConfigInvalid;
    };
    const narrowed = std.math.cast(T, value) orelse {
        diagnostic.* = .{ .target = target, .output = output, .field_name = field_name, .ident_name = ident, .reason = .integer_out_of_range };
        return error.TargetConfigInvalid;
    };
    if (!requirement.accepts(narrowed)) {
        diagnostic.* = .{ .target = target, .output = output, .field_name = field_name, .ident_name = ident, .reason = requirement.resolveReason() };
        return error.TargetConfigInvalid;
    }
    out.* = narrowed;
    allocator.free(ident);
    ident_slot.* = null;
}

fn topLevelConstNode(
    checked_module: *const checked.CheckedModuleArtifact,
    ident: []const u8,
    reason: *TargetConfigResolveReason,
) ?checked.ConstNodeId {
    for (checked_module.top_level_values.entries.items()) |entry| {
        const source_name = checked_module.canonical_names.exportNameText(entry.source_name);
        if (!Ident.textEql(source_name, ident)) continue;

        const const_ref = switch (entry.value) {
            .const_ref => |ref| ref,
            .procedure_binding => {
                reason.* = .not_constant;
                return null;
            },
        };
        const template = checked_module.const_templates.get(const_ref);
        return switch (template.state) {
            .stored_const => |stored| stored.node,
            // A polymorphic constant is read as its canonical instance,
            // which every compilation evaluates (design.md "Polymorphic
            // Constants").
            .eval_template => blk: {
                const pattern = switch (const_ref.owner) {
                    .top_level_binding => |binding| binding.pattern,
                    .hoisted_root => break :blk unevaluated(reason),
                };
                const constant = checked_module.compile_time_roots.lookupIdByPattern(pattern) orelse break :blk unevaluated(reason);
                const canonical = checked_module.compile_time_roots.canonicalInstance(constant) orelse break :blk unevaluated(reason);
                break :blk switch (checked_module.compile_time_roots.root(canonical).payload) {
                    .const_node => |node| node,
                    .pending, .unevaluated, .fn_value, .discarded, .expect, .runtime => unevaluated(reason),
                };
            },
            .reserved => unevaluated(reason),
            .unimplemented => blk: {
                reason.* = .unimplemented_declaration;
                break :blk null;
            },
        };
    }

    reason.* = .missing_top_level_value;
    return null;
}

fn unevaluated(reason: *TargetConfigResolveReason) ?checked.ConstNodeId {
    reason.* = .unevaluated_constant;
    return null;
}

fn constWasmTag(checked_module: *const checked.CheckedModuleArtifact, node: checked.ConstNodeId) ?[]const u8 {
    if (checked_module.const_store.imageOf(node)) |image| {
        const literal = checked_module.const_store.imageLiteral(image) orelse return null;
        return switch (literal) {
            .tag => |name| checked_module.canonical_names.tagLabelText(name),
            .scalar, .str => null,
        };
    }
    const value = checked_module.const_store.get(node);
    if (value == .nominal) return constWasmTag(checked_module, value.nominal.backing);
    if (value != .tag or value.tag.payloads.len != 0) return null;
    return value.tag.tag_name;
}

fn constUnsigned(
    checked_module: *const checked.CheckedModuleArtifact,
    node: checked.ConstNodeId,
    reason: *TargetConfigResolveReason,
) ?u64 {
    if (checked_module.const_store.imageOf(node)) |image| {
        if (checked_module.const_store.imageLiteral(image)) |literal| switch (literal) {
            .scalar => |scalar| return scalarUnsigned(scalar, reason),
            .tag, .str => {},
        };
        reason.* = .expected_unsigned_integer;
        return null;
    }
    const value = checked_module.const_store.get(node);
    if (value == .nominal) return constUnsigned(checked_module, value.nominal.backing, reason);
    reason.* = .expected_unsigned_integer;
    return null;
}

fn scalarUnsigned(scalar: checked.ConstScalar, reason: *TargetConfigResolveReason) ?u64 {
    const value: u128 = switch (scalar) {
        inline .u8, .u16, .u32, .u64, .u128 => |v| v,
        inline .i8, .i16, .i32, .i64, .i128 => |v| signedScalarUnsigned(v, reason) orelse return null,
        .dec_bits => |v| decScalarUnsigned(v, reason) orelse return null,
        .f32_bits, .f64_bits => {
            reason.* = .expected_unsigned_integer;
            return null;
        },
    };

    return std.math.cast(u64, value) orelse {
        reason.* = .integer_out_of_range;
        return null;
    };
}

fn signedScalarUnsigned(value: anytype, reason: *TargetConfigResolveReason) ?u128 {
    if (value < 0) {
        reason.* = .expected_unsigned_integer;
        return null;
    }
    return @intCast(value);
}

fn decScalarUnsigned(value: i128, reason: *TargetConfigResolveReason) ?u128 {
    const scale = builtins.dec.RocDec.one_point_zero_i128;
    if (value < 0 or @rem(value, scale) != 0) {
        reason.* = .expected_unsigned_integer;
        return null;
    }
    const whole = @divTrunc(value, scale);
    return @intCast(whole);
}

// Tests
const testing = std.testing;

test "getLinkSpec returns correct spec for supported target" {
    const config = TargetsConfig{
        .inputs_dir = "targets",
        .targets = &.{
            .{ .target = .x64mac, .output = .exe, .items = &.{ .{ .file_path = "libhost.a" }, .app } },
            .{ .target = .arm64mac, .output = .shared, .items = &.{.app} },
        },
    };

    const spec = config.getLinkSpec(.x64mac);
    try testing.expect(spec != null);
    try testing.expectEqual(RocTarget.x64mac, spec.?.target);
    try testing.expectEqual(OutputKind.exe, spec.?.output);
    try testing.expectEqual(@as(usize, 2), spec.?.items.len);

    const shared_spec = config.getLinkSpec(.arm64mac);
    try testing.expectEqual(OutputKind.shared, shared_spec.?.output);
}

test "getLinkSpec returns null for unsupported target" {
    const config = TargetsConfig{
        .inputs_dir = "targets",
        .targets = &.{
            .{ .target = .x64mac, .output = .exe, .items = &.{.app} },
        },
    };

    // x64musl is not in the config
    const spec = config.getLinkSpec(.x64musl);
    try testing.expect(spec == null);
}

test "fromAST accepts explicit hostless targets section" {
    const allocator = testing.allocator;

    const source =
        \\platform ""
        \\    requires { make_glue : List({}) -> Try(List({}), Str) }
        \\    exposes []
        \\    packages {}
    ++ "\n    provides { \"" ++ @import("builtins").shim_symbols.roc_make_glue ++ "\": make_glue_for_host }\n" ++
        \\    targets: {}
        \\
    ;

    const source_copy = try allocator.dupe(u8, source);
    defer allocator.free(source_copy);

    var env = try base.CommonEnv.init(allocator, source_copy);
    defer env.deinit(allocator);

    const ast = try parse.file(allocator, &env);
    defer ast.deinit();

    try testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    var diagnostic: TargetsConfigDiagnostic = undefined;
    const maybe_config = try TargetsConfig.fromAST(allocator, ast, &diagnostic);
    try testing.expect(maybe_config != null);

    const config = maybe_config.?;
    defer config.deinit(allocator);

    try testing.expect(config.inputs_dir == null);
    try testing.expectEqual(@as(usize, 0), config.targets.len);
}

test "fromAST captures explicit wasm exports" {
    const allocator = testing.allocator;

    const source =
        \\platform ""
        \\    requires { main : {} }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_main": main_for_host }
        \\    targets: {
        \\        inputs_dir: "targets/",
        \\        wasm32: {
        \\            inputs: ["host.wasm", app],
        \\            output: Shared,
        \\            exports: ["start", "update"],
        \\        },
        \\    }
        \\
    ;

    const source_copy = try allocator.dupe(u8, source);
    defer allocator.free(source_copy);

    var env = try base.CommonEnv.init(allocator, source_copy);
    defer env.deinit(allocator);

    const ast = try parse.file(allocator, &env);
    defer ast.deinit();

    try testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    var diagnostic: TargetsConfigDiagnostic = undefined;
    const maybe_config = try TargetsConfig.fromAST(allocator, ast, &diagnostic);
    try testing.expect(maybe_config != null);

    const config = maybe_config.?;
    defer config.deinit(allocator);

    try testing.expectEqual(@as(usize, 1), config.targets.len);
    const exports = config.targets[0].wasm.?.exports.?;
    try testing.expectEqual(@as(usize, 2), exports.len);
    try testing.expectEqualStrings("start", exports[0]);
    try testing.expectEqualStrings("update", exports[1]);
}

test "fromAST captures punned wasm identifier config" {
    const allocator = testing.allocator;

    const source =
        \\platform ""
        \\    requires { main : {} }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_main": main_for_host }
        \\    targets: {
        \\        inputs_dir: "targets/",
        \\        wasm32: {
        \\            inputs: ["libhost.a", app],
        \\            output: Shared,
        \\            exports: [],
        \\            export_stack,
        \\            import_memory,
        \\            minimum_memory,
        \\            maximum_memory,
        \\            initial_stack_size,
        \\            global_base,
        \\        },
        \\    }
        \\
        \\export_stack = No
        \\import_memory = Zeroed
        \\minimum_memory = 65536
        \\maximum_memory = 65536
        \\initial_stack_size = 14752
        \\global_base = 6592
        \\
    ;

    const source_copy = try allocator.dupe(u8, source);
    defer allocator.free(source_copy);

    var env = try base.CommonEnv.init(allocator, source_copy);
    defer env.deinit(allocator);

    const ast = try parse.file(allocator, &env);
    defer ast.deinit();

    try testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    var diagnostic: TargetsConfigDiagnostic = undefined;
    const maybe_config = try TargetsConfig.fromAST(allocator, ast, &diagnostic);
    try testing.expect(maybe_config != null);

    const config = maybe_config.?;
    defer config.deinit(allocator);

    try testing.expectEqual(@as(usize, 1), config.targets.len);
    try testing.expectEqual(OutputKind.shared, config.targets[0].output);
    const wasm = config.targets[0].wasm orelse return error.TestUnexpectedResult;
    try testing.expectEqualStrings("export_stack", wasm.export_stack_ident.?);
    try testing.expectEqualStrings("import_memory", wasm.import_memory_ident.?);
    try testing.expectEqualStrings("minimum_memory", wasm.minimum_memory_ident.?);
    try testing.expectEqualStrings("maximum_memory", wasm.maximum_memory_ident.?);
    try testing.expectEqualStrings("initial_stack_size", wasm.initial_stack_size_ident.?);
    try testing.expectEqualStrings("global_base", wasm.global_base_ident.?);
}

test "validateDeclaredTargetFilesExist checks selected target files" {
    const allocator = testing.allocator;

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.createDir(testing.io, "targets", .default_dir);
    try tmp.dir.createDir(testing.io, "targets/x64mac", .default_dir);
    try tmp.dir.createDir(testing.io, "targets/wasm32", .default_dir);
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "targets/x64mac/libhost.a", .data = "" });

    const platform_dir = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(platform_dir);
    const filesystem = CoreCtx.default(allocator, allocator, testing.io);

    const x64_items: []const LinkItem = &.{ .{ .file_path = "libhost.a" }, .app };
    const wasm_items: []const LinkItem = &.{ .{ .file_path = "host.wasm" }, .app };
    const specs: []const TargetLinkSpec = &.{
        .{ .target = .x64mac, .output = .shared, .items = x64_items },
        .{ .target = .wasm32, .output = .shared, .items = wasm_items },
    };
    const config = TargetsConfig{
        .inputs_dir = "targets",
        .targets = specs,
    };

    const x64_validation = try config.validateDeclaredTargetFilesExist(allocator, filesystem, platform_dir, .x64mac);
    defer x64_validation.deinit(allocator);

    try testing.expectEqual(@as(usize, 0), x64_validation.issues.len);

    const wasm_validation = try config.validateDeclaredTargetFilesExist(allocator, filesystem, platform_dir, .wasm32);
    defer wasm_validation.deinit(allocator);

    try testing.expectEqual(@as(usize, 1), wasm_validation.issues.len);
    try testing.expect(wasm_validation.issues[0] == .missing_target_file);
    const missing_file = wasm_validation.issues[0].missing_target_file;
    try testing.expectEqual(RocTarget.wasm32, missing_file.target);
    try testing.expectEqual(OutputKind.shared, missing_file.output);
    try testing.expectEqualStrings("host.wasm", missing_file.file_path);
    const expected_path = try std.fs.path.join(allocator, &.{ platform_dir, "targets", "wasm32", "host.wasm" });
    defer allocator.free(expected_path);
    try testing.expectEqualStrings(expected_path, missing_file.expected_full_path);
}

test "validateDeclaredTargetFilesExist uses default targets directory" {
    const allocator = testing.allocator;

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    const platform_dir = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(platform_dir);
    const filesystem = CoreCtx.default(allocator, allocator, testing.io);

    const items: []const LinkItem = &.{ .{ .file_path = "libhost.a" }, .app };
    const specs: []const TargetLinkSpec = &.{
        .{ .target = .x64mac, .output = .exe, .items = items },
    };
    const config = TargetsConfig{
        .inputs_dir = null,
        .targets = specs,
    };

    const validation = try config.validateDeclaredTargetFilesExist(allocator, filesystem, platform_dir, .x64mac);
    defer validation.deinit(allocator);

    try testing.expectEqual(@as(usize, 1), validation.issues.len);
    try testing.expect(validation.issues[0] == .missing_inputs_directory);
    const missing_dir = validation.issues[0].missing_inputs_directory;
    try testing.expectEqualStrings("targets", missing_dir.inputs_dir);
    try testing.expect(std.mem.endsWith(u8, missing_dir.expected_path, "targets"));
}

test "issue 13828: validateDeclaredTargetFilesExist spells header paths with native separators" {
    const allocator = testing.allocator;

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    const platform_dir = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(platform_dir);
    const filesystem = CoreCtx.default(allocator, allocator, testing.io);

    const items: []const LinkItem = &.{ .{ .file_path = "./lib/libhost.a" }, .app };
    const specs: []const TargetLinkSpec = &.{
        .{ .target = .x64mac, .output = .exe, .items = items },
    };
    const config = TargetsConfig{
        .inputs_dir = "./targets/",
        .targets = specs,
    };

    const missing_dir_validation = try config.validateDeclaredTargetFilesExist(allocator, filesystem, platform_dir, .x64mac);
    defer missing_dir_validation.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), missing_dir_validation.issues.len);
    const missing_dir = missing_dir_validation.issues[0].missing_inputs_directory;
    try testing.expectEqualStrings("./targets/", missing_dir.inputs_dir);
    const expected_dir = try std.fs.path.join(allocator, &.{ platform_dir, "targets" });
    defer allocator.free(expected_dir);
    try testing.expectEqualStrings(expected_dir, missing_dir.expected_path);

    try tmp.dir.createDirPath(testing.io, "targets");
    const missing_file_validation = try config.validateDeclaredTargetFilesExist(allocator, filesystem, platform_dir, .x64mac);
    defer missing_file_validation.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), missing_file_validation.issues.len);
    const missing_file = missing_file_validation.issues[0].missing_target_file;
    try testing.expectEqualStrings("./lib/libhost.a", missing_file.file_path);
    const expected_file = try std.fs.path.join(allocator, &.{ platform_dir, "targets", "x64mac", "lib", "libhost.a" });
    defer allocator.free(expected_file);
    try testing.expectEqualStrings(expected_file, missing_file.expected_full_path);
}

test "issue 13828: validateDeclaredTargetFilesExist finds inputs under a Windows verbatim platform path" {
    if (builtin.os.tag != .windows) return error.SkipZigTest;
    const allocator = testing.allocator;

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.createDirPath(testing.io, "targets\\x64win");
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "targets\\x64win\\host.lib", .data = "" });

    const real_dir = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(real_dir);
    const platform_dir = try std.mem.concat(allocator, u8, &.{ "\\\\?\\", real_dir });
    defer allocator.free(platform_dir);
    const filesystem = CoreCtx.default(allocator, allocator, testing.io);

    const items: []const LinkItem = &.{ .{ .file_path = "host.lib" }, .app };
    const specs: []const TargetLinkSpec = &.{
        .{ .target = .x64win, .output = .exe, .items = items },
    };
    const config = TargetsConfig{
        .inputs_dir = "targets/",
        .targets = specs,
    };

    const validation = try config.validateDeclaredTargetFilesExist(allocator, filesystem, platform_dir, .x64win);
    defer validation.deinit(allocator);
    try testing.expectEqual(@as(usize, 0), validation.issues.len);
}

fn platformSourceWithTargets(comptime targets: []const u8) []const u8 {
    return
    \\platform ""
    \\    requires { main : {} }
    \\    exposes []
    \\    packages {}
    \\    provides { "roc_main": main_for_host }
    \\    targets: {
    \\
    ++ targets ++
        \\    }
        \\
    ;
}

fn expectInvalidTargetPath(
    comptime targets: []const u8,
    expected_field: TargetPathField,
    expected_problem: TargetPathProblem,
    expected_path: []const u8,
) (Allocator.Error || error{ TestExpectedEqual, TestExpectedError })!void {
    const allocator = testing.allocator;

    const source_copy = try allocator.dupe(u8, platformSourceWithTargets(targets));
    defer allocator.free(source_copy);

    var env = try base.CommonEnv.init(allocator, source_copy);
    defer env.deinit(allocator);

    const ast = try parse.file(allocator, &env);
    defer ast.deinit();

    try testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    var diagnostic: TargetsConfigDiagnostic = undefined;
    const result = TargetsConfig.fromAST(allocator, ast, &diagnostic);
    if (result) |maybe_config| {
        if (maybe_config) |config| config.deinit(allocator);
        return error.TestExpectedError;
    } else |err| {
        try testing.expectEqual(error.InvalidTargetConfig, err);
    }

    const path_diagnostic = diagnostic.path;
    try testing.expectEqual(expected_field, path_diagnostic.field);
    try testing.expectEqual(expected_problem, path_diagnostic.problem);
    try testing.expectEqualStrings(expected_path, path_diagnostic.path);
    try testing.expectEqualStrings(
        expected_path,
        source_copy[path_diagnostic.region.start.offset..path_diagnostic.region.end.offset],
    );
}

test "fromAST rejects target file with leading parent component" {
    try expectInvalidTargetPath(
        \\        x64linux: { inputs: ["../../../../etc/secret.a", app] },
        \\
    , .input_file, .parent_component, "../../../../etc/secret.a");
}

test "fromAST rejects target file with parent component in the middle" {
    try expectInvalidTargetPath(
        \\        x64linux: { inputs: ["sub/../../escape.a", app] },
        \\
    , .input_file, .parent_component, "sub/../../escape.a");
}

test "fromAST rejects target file with backslash parent component" {
    try expectInvalidTargetPath(
        \\        x64linux: { inputs: ["sub\\..\\..\\escape.a", app] },
        \\
    , .input_file, .parent_component, "sub\\\\..\\\\..\\\\escape.a");
}

test "fromAST rejects absolute target file" {
    try expectInvalidTargetPath(
        \\        x64linux: { inputs: ["/abs/libhost.a", app] },
        \\
    , .input_file, .absolute, "/abs/libhost.a");
}

test "fromAST rejects target file with drive prefix" {
    try expectInvalidTargetPath(
        \\        x64linux: { inputs: ["C:\\x\\libhost.a", app] },
        \\
    , .input_file, .windows_prefix, "C:\\\\x\\\\libhost.a");
}

test "fromAST rejects target file with UNC prefix" {
    try expectInvalidTargetPath(
        \\        x64linux: { inputs: ["\\\\server\\share\\libhost.a", app] },
        \\
    , .input_file, .windows_prefix, "\\\\\\\\server\\\\share\\\\libhost.a");
}

test "fromAST rejects inputs_dir with leading parent component" {
    try expectInvalidTargetPath(
        \\        inputs_dir: "../../outside",
        \\        x64linux: { inputs: ["libhost.a", app] },
        \\
    , .inputs_dir, .parent_component, "../../outside");
}

test "fromAST rejects inputs_dir with parent component in the middle" {
    try expectInvalidTargetPath(
        \\        inputs_dir: "targets/../..",
        \\        x64linux: { inputs: ["libhost.a", app] },
        \\
    , .inputs_dir, .parent_component, "targets/../..");
}

test "fromAST rejects absolute inputs_dir" {
    try expectInvalidTargetPath(
        \\        inputs_dir: "/abs",
        \\        x64linux: { inputs: ["libhost.a", app] },
        \\
    , .inputs_dir, .absolute, "/abs");
}

test "fromAST rejects inputs_dir with drive prefix" {
    try expectInvalidTargetPath(
        \\        inputs_dir: "C:\\x",
        \\        x64linux: { inputs: ["libhost.a", app] },
        \\
    , .inputs_dir, .windows_prefix, "C:\\\\x");
}

test "fromAST rejects inputs_dir with UNC prefix" {
    try expectInvalidTargetPath(
        \\        inputs_dir: "\\\\server\\share",
        \\        x64linux: { inputs: ["libhost.a", app] },
        \\
    , .inputs_dir, .windows_prefix, "\\\\\\\\server\\\\share");
}

fn expectInvalidTargetEntry(
    comptime targets: []const u8,
    expected_problem: TargetEntryProblem,
    expected_target: RocTarget,
    expected_name: []const u8,
) (Allocator.Error || error{ TestExpectedEqual, TestExpectedError })!void {
    const allocator = testing.allocator;

    const source_copy = try allocator.dupe(u8, platformSourceWithTargets(targets));
    defer allocator.free(source_copy);

    var env = try base.CommonEnv.init(allocator, source_copy);
    defer env.deinit(allocator);

    const ast = try parse.file(allocator, &env);
    defer ast.deinit();

    try testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    var diagnostic: TargetsConfigDiagnostic = undefined;
    const result = TargetsConfig.fromAST(allocator, ast, &diagnostic);
    if (result) |maybe_config| {
        if (maybe_config) |config| config.deinit(allocator);
        return error.TestExpectedError;
    } else |err| {
        try testing.expectEqual(error.InvalidTargetConfig, err);
    }

    const entry_diagnostic = diagnostic.entry;
    try testing.expectEqual(expected_problem, entry_diagnostic.problem);
    try testing.expectEqual(expected_target, entry_diagnostic.target);
    try testing.expectEqualStrings(expected_name, entry_diagnostic.field_name);
    try testing.expectEqualStrings(
        expected_name,
        source_copy[entry_diagnostic.region.start.offset..entry_diagnostic.region.end.offset],
    );
}

test "fromAST rejects an unknown target field" {
    try expectInvalidTargetEntry(
        \\        wasm32: { inputs: ["host.wasm", app], exports: [], stack_first: False },
        \\
    , .unknown_field, .wasm32, "stack_first");
}

test "fromAST rejects a field given twice, including through its other spelling" {
    try expectInvalidTargetEntry(
        \\        wasm32: { inputs: ["host.wasm", app], exports: [], minimum_memory: 65536, initial_memory: 131072 },
        \\
    , .duplicate_field, .wasm32, "initial_memory");
}

test "fromAST rejects a wasm field on a native target" {
    try expectInvalidTargetEntry(
        \\        x64linux: { inputs: ["host.o", app], global_base: 1024 },
        \\
    , .wasm_only_field, .x64linux, "global_base");
}

test "fromAST rejects an unknown input identifier" {
    try expectInvalidTargetEntry(
        \\        x64linux: { inputs: ["host.o", ap] },
        \\
    , .unknown_input, .x64linux, "ap");
}

test "fromAST rejects an unknown output kind" {
    try expectInvalidTargetEntry(
        \\        x64linux: { inputs: ["host.o", app], output: Library },
        \\
    , .expected_output_kind, .x64linux, "output");
}

test "fromAST accepts executable targets without a relocation declaration" {
    const allocator = testing.allocator;
    const source = try allocator.dupe(u8, platformSourceWithTargets(
        \\        x64musl: { inputs: ["rcrt1.o", app] },
        \\        x64glibc: { inputs: ["Scrt1.o", app] },
        \\        arm64mac: { inputs: ["host.o", app] },
        \\        x64win: { inputs: ["host.lib", app] },
        \\        arm64musl: { inputs: [app], output: Archive },
        \\
    ));
    defer allocator.free(source);
    var env = try base.CommonEnv.init(allocator, source);
    defer env.deinit(allocator);
    const ast = try parse.file(allocator, &env);
    defer ast.deinit();
    try testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);
    var diagnostic: TargetsConfigDiagnostic = undefined;
    const config = (try TargetsConfig.fromAST(allocator, ast, &diagnostic)).?;
    defer config.deinit(allocator);
    for ([_]RocTarget{ .x64musl, .x64glibc, .arm64mac, .x64win }) |target| {
        try testing.expectEqual(OutputKind.exe, config.getLinkSpec(target).?.output);
    }
    try testing.expectEqual(OutputKind.archive, config.getLinkSpec(.arm64musl).?.output);
}

test "fromAST rejects an export that is not a string" {
    try expectInvalidTargetEntry(
        \\        wasm32: { inputs: ["host.wasm", app], exports: ["start", 7] },
        \\
    , .expected_export_names, .wasm32, "exports");
}

test "fromAST rejects invalid and conflicting export_stack settings" {
    try expectInvalidTargetEntry(
        \\        x64linux: { inputs: [app], export_stack: No },
        \\
    , .wasm_only_field, .x64linux, "export_stack");
    try expectInvalidTargetEntry(
        \\        wasm32: { inputs: [app], exports: [], export_stack: Zeroed },
        \\
    , .expected_export_stack, .wasm32, "export_stack");
    try expectInvalidTargetEntry(
        \\        wasm32v1: { inputs: [app], exports: [], export_stack: 0 },
        \\
    , .expected_export_stack, .wasm32v1, "export_stack");
    try expectInvalidTargetEntry(
        \\        wasm32: { inputs: [app], export_stack: No, exports: ["__stack_low"] },
        \\
    , .stack_export_conflict, .wasm32, "export_stack");
    try expectInvalidTargetEntry(
        \\        wasm32v1: { inputs: [app], exports: ["roc_wasm_set_stack_pointer"], export_stack: No },
        \\
    , .stack_export_conflict, .wasm32v1, "export_stack");
}

test "fromAST rejects an unknown import_memory tag" {
    try expectInvalidTargetEntry(
        \\        wasm32: { inputs: ["host.wasm", app], exports: [], import_memory: Shared },
        \\
    , .expected_import_memory, .wasm32, "import_memory");
}

test "fromAST rejects a memory size that is not a whole number" {
    try expectInvalidTargetEntry(
        \\        wasm32: { inputs: ["host.wasm", app], exports: [], maximum_memory: "lots" },
        \\
    , .expected_unsigned_integer, .wasm32, "maximum_memory");
}

test "fromAST rejects a global_base literal outside u32" {
    try expectInvalidTargetEntry(
        \\        wasm32: { inputs: ["host.wasm", app], exports: [], global_base: 0x1_0000_0000 },
        \\
    , .integer_out_of_range, .wasm32, "global_base");
}

test "fromAST rejects a zero global_base" {
    try expectInvalidTargetEntry(
        \\        wasm32: { inputs: ["host.wasm", app], exports: [], global_base: 0 },
        \\
    , .expected_positive_integer, .wasm32, "global_base");
}

test "issue 13368: fromAST rejects memory sizes no link can lay out" {
    const cases = [_]struct { field: []const u8, value: []const u8, problem: TargetEntryProblem }{
        .{ .field = "minimum_memory", .value = "0", .problem = .invalid_memory_size },
        .{ .field = "minimum_memory", .value = "1", .problem = .invalid_memory_size },
        .{ .field = "minimum_memory", .value = "65537", .problem = .invalid_memory_size },
        .{ .field = "minimum_memory", .value = "4294967296", .problem = .invalid_memory_size },
        .{ .field = "minimum_memory", .value = "4295032832", .problem = .invalid_memory_size },
        .{ .field = "maximum_memory", .value = "0", .problem = .invalid_memory_size },
        .{ .field = "maximum_memory", .value = "100000", .problem = .invalid_memory_size },
        .{ .field = "maximum_memory", .value = "4294967296", .problem = .invalid_memory_size },
        .{ .field = "maximum_memory", .value = "4295032832", .problem = .invalid_memory_size },
        .{ .field = "initial_stack_size", .value = "0", .problem = .invalid_stack_size },
        .{ .field = "initial_stack_size", .value = "24", .problem = .invalid_stack_size },
        .{ .field = "initial_stack_size", .value = "4294967296", .problem = .invalid_stack_size },
    };
    inline for (cases) |case| {
        try expectInvalidTargetEntry(
            "        wasm32: { inputs: [\"host.wasm\", app], exports: [], " ++ case.field ++ ": " ++ case.value ++ " },\n",
            case.problem,
            .wasm32,
            case.field,
        );
    }
}

test "issue 13368: fromAST accepts the smallest and largest memory sizes" {
    const allocator = testing.allocator;
    const cases = [_]struct { minimum: u64, maximum: u64, stack: u64, source: []const u8 }{
        .{ .minimum = 65536, .maximum = 65536, .stack = 16, .source = "minimum_memory: 65536, maximum_memory: 65536, initial_stack_size: 16" },
        .{ .minimum = 4294901760, .maximum = 4294901760, .stack = 4294967280, .source = "minimum_memory: 4294901760, maximum_memory: 4294901760, initial_stack_size: 4294967280" },
    };
    inline for (cases) |case| {
        const source_copy = try allocator.dupe(u8, platformSourceWithTargets("        wasm32: { inputs: [\"host.wasm\", app], exports: [], " ++ case.source ++ " },\n"));
        defer allocator.free(source_copy);
        var env = try base.CommonEnv.init(allocator, source_copy);
        defer env.deinit(allocator);
        const ast = try parse.file(allocator, &env);
        defer ast.deinit();

        var diagnostic: TargetsConfigDiagnostic = undefined;
        const config = (try TargetsConfig.fromAST(allocator, ast, &diagnostic)).?;
        defer config.deinit(allocator);
        const wasm = config.targets[0].wasm.?;
        try testing.expectEqual(@as(?u64, case.minimum), wasm.minimum_memory);
        try testing.expectEqual(@as(?u64, case.maximum), wasm.maximum_memory);
        try testing.expectEqual(@as(?u64, case.stack), wasm.initial_stack_size);
    }
}

test "fromAST accepts nested relative target paths" {
    const allocator = testing.allocator;

    const source_copy = try allocator.dupe(u8, platformSourceWithTargets(
        \\        inputs_dir: "platform/targets/",
        \\        x64linux: { inputs: ["sub/host.a", "./crt1.o", "..hidden/lib.a", app] },
        \\
    ));
    defer allocator.free(source_copy);

    var env = try base.CommonEnv.init(allocator, source_copy);
    defer env.deinit(allocator);

    const ast = try parse.file(allocator, &env);
    defer ast.deinit();

    try testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    var diagnostic: TargetsConfigDiagnostic = undefined;
    const config = (try TargetsConfig.fromAST(allocator, ast, &diagnostic)) orelse return error.TestUnexpectedResult;
    defer config.deinit(allocator);

    try testing.expectEqualStrings("platform/targets/", config.inputs_dir.?);
    const items = config.targets[0].items;
    try testing.expectEqual(@as(usize, 4), items.len);
    try testing.expectEqualStrings("sub/host.a", items[0].file_path);
    try testing.expectEqualStrings("./crt1.o", items[1].file_path);
    try testing.expectEqualStrings("..hidden/lib.a", items[2].file_path);
    try testing.expect(items[3] == .app);
}

fn expectIsolatedItems(spec: TargetLinkSpec, expected: ?[]const []const u8) error{ TestExpectedEqual, TestUnexpectedResult }!void {
    const isolated_spec = spec.isolated() orelse {
        if (expected != null) return error.TestUnexpectedResult;
        return;
    };
    const names = expected orelse return error.TestUnexpectedResult;
    try testing.expectEqual(OutputKind.exe, isolated_spec.output);
    try testing.expectEqual(names.len, isolated_spec.items.len);
    for (names, isolated_spec.items) |name, item| {
        if (std.mem.eql(u8, name, "app")) {
            try testing.expect(item == .app);
        } else {
            try testing.expectEqualStrings(name, item.file_path);
        }
    }
}

test "fromAST applies the isolated record to every target that lists a replaced input" {
    const allocator = testing.allocator;

    const source_copy = try allocator.dupe(u8, platformSourceWithTargets(
        \\        inputs_dir: "targets/",
        \\        isolated: {
        \\            "libhost.a": "libhost_isolated.a",
        \\            "host.lib": "host_isolated.lib",
        \\        },
        \\        x64musl: { inputs: ["crt1.o", "libhost.a", app, "libc.a"] },
        \\        x64win: { inputs: ["host.lib", app] },
        \\        arm64mac: { inputs: ["other.a", app] },
        \\
    ));
    defer allocator.free(source_copy);

    var env = try base.CommonEnv.init(allocator, source_copy);
    defer env.deinit(allocator);

    const ast = try parse.file(allocator, &env);
    defer ast.deinit();
    try testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    var diagnostic: TargetsConfigDiagnostic = undefined;
    const config = (try TargetsConfig.fromAST(allocator, ast, &diagnostic)) orelse return error.TestUnexpectedResult;
    defer config.deinit(allocator);

    try testing.expect(config.supportsIsolatedEffects());
    try expectIsolatedItems(config.getLinkSpec(.x64musl).?, &.{ "crt1.o", "libhost_isolated.a", "app", "libc.a" });
    try expectIsolatedItems(config.getLinkSpec(.x64win).?, &.{ "host_isolated.lib", "app" });
    // No entry replaces one of this target's inputs, so it has no
    // isolated-effects link.
    try expectIsolatedItems(config.getLinkSpec(.arm64mac).?, null);
    // The ordinary link is unchanged.
    try testing.expectEqualStrings("libhost.a", config.getLinkSpec(.x64musl).?.items[1].file_path);
}

test "fromAST lets a target list its whole isolated link" {
    const allocator = testing.allocator;

    const source_copy = try allocator.dupe(u8, platformSourceWithTargets(
        \\        inputs_dir: "targets/",
        \\        isolated: { "libhost.a": "libhost_isolated.a" },
        \\        x64musl: { inputs: ["libhost.a", app], isolated_inputs: ["crt1.o", "runner.a", app] },
        \\        arm64musl: { inputs: ["libhost.a", app] },
        \\
    ));
    defer allocator.free(source_copy);

    var env = try base.CommonEnv.init(allocator, source_copy);
    defer env.deinit(allocator);

    const ast = try parse.file(allocator, &env);
    defer ast.deinit();
    try testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    var diagnostic: TargetsConfigDiagnostic = undefined;
    const config = (try TargetsConfig.fromAST(allocator, ast, &diagnostic)) orelse return error.TestUnexpectedResult;
    defer config.deinit(allocator);

    try expectIsolatedItems(config.getLinkSpec(.x64musl).?, &.{ "crt1.o", "runner.a", "app" });
    try expectIsolatedItems(config.getLinkSpec(.arm64musl).?, &.{ "libhost_isolated.a", "app" });
}

test "a targets section without isolated inputs supports no isolated effects" {
    const allocator = testing.allocator;

    const source_copy = try allocator.dupe(u8, platformSourceWithTargets(
        \\        inputs_dir: "targets/",
        \\        x64musl: { inputs: ["libhost.a", app] },
        \\
    ));
    defer allocator.free(source_copy);

    var env = try base.CommonEnv.init(allocator, source_copy);
    defer env.deinit(allocator);

    const ast = try parse.file(allocator, &env);
    defer ast.deinit();

    var diagnostic: TargetsConfigDiagnostic = undefined;
    const config = (try TargetsConfig.fromAST(allocator, ast, &diagnostic)) orelse return error.TestUnexpectedResult;
    defer config.deinit(allocator);

    try testing.expect(!config.supportsIsolatedEffects());
    try expectIsolatedItems(config.getLinkSpec(.x64musl).?, null);
}

fn expectInvalidIsolatedSubstitution(
    comptime targets: []const u8,
    expected_problem: IsolatedSubstitutionProblem,
    expected_file: []const u8,
) (Allocator.Error || error{ TestExpectedEqual, TestExpectedError })!void {
    const allocator = testing.allocator;

    const source_copy = try allocator.dupe(u8, platformSourceWithTargets(targets));
    defer allocator.free(source_copy);

    var env = try base.CommonEnv.init(allocator, source_copy);
    defer env.deinit(allocator);

    const ast = try parse.file(allocator, &env);
    defer ast.deinit();
    try testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    var diagnostic: TargetsConfigDiagnostic = undefined;
    const result = TargetsConfig.fromAST(allocator, ast, &diagnostic);
    if (result) |maybe_config| {
        if (maybe_config) |config| config.deinit(allocator);
        return error.TestExpectedError;
    } else |err| {
        try testing.expectEqual(error.InvalidTargetConfig, err);
    }

    try testing.expectEqual(expected_problem, diagnostic.isolated.problem);
    try testing.expectEqualStrings(expected_file, diagnostic.isolated.file_name);
}

test "fromAST rejects an isolated entry that replaces no target's input" {
    try expectInvalidIsolatedSubstitution(
        \\        isolated: { "libhost.a": "libhost_isolated.a", "missing.a": "other.a" },
        \\        x64musl: { inputs: ["libhost.a", app] },
        \\
    , .replaces_no_input, "missing.a");
}

test "fromAST rejects an isolated entry given twice" {
    try expectInvalidIsolatedSubstitution(
        \\        isolated: { "libhost.a": "a.a", "libhost.a": "b.a" },
        \\        x64musl: { inputs: ["libhost.a", app] },
        \\
    , .duplicate_file, "libhost.a");
}

test "fromAST rejects an isolated entry that replaces a file with itself" {
    try expectInvalidIsolatedSubstitution(
        \\        isolated: { "libhost.a": "libhost.a" },
        \\        x64musl: { inputs: ["libhost.a", app] },
        \\
    , .replaced_by_itself, "libhost.a");
}

test "fromAST rejects an isolated entry whose replacement is not a string" {
    try expectInvalidIsolatedSubstitution(
        \\        isolated: { "libhost.a": 5 },
        \\        x64musl: { inputs: ["libhost.a", app] },
        \\
    , .expected_file_name, "libhost.a");
}

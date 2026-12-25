//! Build session management for LSP operations.
//!
//! This module encapsulates the repeated pattern of:
//! - Converting URIs to paths
//! - Creating a BuildEnv
//! - Setting up file overrides
//! - Building and draining reports
//! - Finding the module environment
//!
//! This eliminates ~40 lines of duplication across 6 functions in syntax.zig.

const std = @import("std");
const compile = @import("compile");
const can = @import("can");
const uri_util = @import("uri.zig");

const BuildEnv = compile.BuildEnv;
const CoreCtx = compile.CoreCtx;
const ModuleEnv = can.ModuleEnv;
const Allocator = std.mem.Allocator;

/// A single build session with automatic cleanup.
/// Encapsulates URI conversion, BuildEnv setup, building, and module lookup.
pub const BuildSession = struct {
    /// Errors that can occur while starting a build session.
    pub const InitError = uri_util.UriToPathError || std.Io.Dir.RealPathFileAllocError;

    allocator: Allocator,
    /// Borrowed pointer to the BuildEnv for this build. Ownership stays with the
    /// caller (typically SyntaxChecker via BuildEnvHandle); deinit does NOT free it.
    env: *BuildEnv,
    absolute_path: [:0]const u8,
    build_succeeded: bool,
    drained_reports: ?[]BuildEnv.DrainedModuleReports = null,

    /// Module environment from successful build (null if build failed)
    cached_module_env: ?*ModuleEnv = null,

    /// Whether we've cached the module env yet
    module_env_cached: bool = false,

    /// Initialize a build session for the given URI.
    /// This handles:
    /// - URI to path conversion
    /// - File override setup
    /// - Building (with the package of the main file that owns the module)
    /// - Report draining
    pub fn init(
        allocator: Allocator,
        std_io: std.Io,
        env: *BuildEnv,
        uri: []const u8,
        override_text: ?[]const u8,
        workspace_root: ?[]const u8,
        main_files: []const []const u8,
    ) InitError!BuildSession {
        // Convert URI to path
        const path = try uri_util.uriToPath(allocator, uri);
        defer allocator.free(path);

        const absolute_path: [:0]u8 = std.Io.Dir.cwd().realPathFileAlloc(std_io, path, allocator) catch
            try allocator.dupeSentinel(u8, path, 0);
        errdefer allocator.free(absolute_path);

        // Set up file override if override text provided.
        // SAFETY: override lives on the stack and its address is stored in env.filesystem.
        // This is safe because env.buildResolvingMain() is synchronous and we restore the Io before returning.
        var override: CoreCtx.ReadFileOverride = undefined;
        const saved_io = env.filesystem;
        if (override_text) |text| {
            override = .{ .path = absolute_path, .content = text, .base = env.filesystem };
            env.filesystem = override.io();
        }
        errdefer if (override_text != null) {
            env.filesystem = saved_io;
        };

        // The workspace folder is the source root of every module in it that
        // no main file owns, just as a `main.roc` of its own would make it.
        const workspace_source_root = try resolveWorkspaceRoot(allocator, std_io, workspace_root);
        defer if (workspace_source_root) |root| allocator.free(root);
        const saved_workspace_source_root = env.workspace_source_root;
        const saved_workspace_main_files = env.workspace_main_files;
        env.workspace_source_root = workspace_source_root;
        env.workspace_main_files = main_files;
        defer {
            env.workspace_source_root = saved_workspace_source_root;
            env.workspace_main_files = saved_workspace_main_files;
        }

        // Build. A canceled build has no result to report.
        const build_succeeded = blk: {
            env.buildResolvingMain(absolute_path, null) catch |err| switch (err) {
                error.Canceled => return error.Canceled,
                else => break :blk false,
            };
            break :blk true;
        };

        // Restore the original Io now that the build is complete.
        if (override_text != null) {
            env.filesystem = saved_io;
        }

        // Drain reports regardless of build success to capture parse errors
        // Parse errors are emitted to the sink even when build fails
        const drained_reports = try env.drainReports();

        return BuildSession{
            .allocator = allocator,
            .env = env,
            .absolute_path = absolute_path,
            .build_succeeded = build_succeeded,
            .drained_reports = drained_reports,
        };
    }

    /// The LSP workspace folder as the build sees it, or null without one. The
    /// folder is resolved the same way as the checked file's own path, so a
    /// checked file inside a symlinked workspace folder is inside it.
    fn resolveWorkspaceRoot(allocator: Allocator, std_io: std.Io, workspace_root: ?[]const u8) InitError!?[:0]const u8 {
        const root = workspace_root orelse return null;
        // A workspace folder that is gone or is not a directory roots nothing.
        return std.Io.Dir.cwd().realPathFileAlloc(std_io, root, allocator) catch |err| switch (err) {
            error.FileNotFound, error.NotDir => null,
            else => |e| e,
        };
    }

    /// Clean up the build session and free allocated memory.
    pub fn deinit(self: *BuildSession) void {
        // Free drained reports
        if (self.drained_reports) |drained| {
            self.freeDrainedReports(drained);
        }

        // Free absolute path
        self.allocator.free(self.absolute_path);
    }

    /// Get the module environment from the current build.
    /// Returns null if the build failed or no module was found.
    pub fn getModuleEnv(self: *BuildSession) ?*ModuleEnv {
        if (self.module_env_cached) {
            return self.cached_module_env;
        }

        self.module_env_cached = true;

        if (!self.build_succeeded) {
            return null;
        }

        if (self.env.findModuleByPath(self.absolute_path)) |module_state| {
            if (module_state.moduleEnv()) |mod_env| {
                self.cached_module_env = mod_env;
                return mod_env;
            }
        }

        // Fallback: try to get the discovered root module by its package identity.
        if (self.env.discovered_pkg_name) |root_pkg_name| {
            if (self.env.rootModule(root_pkg_name)) |root| {
                if (root.moduleEnv()) |root_env| {
                    self.cached_module_env = root_env;
                    return root_env;
                }
            }
        }

        // Fallback: try to get a root module from any coordinator package.
        const coord = self.env.coordinator orelse return null;
        var pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            const root_id = pkg.root_module_id orelse continue;
            const root = pkg.getModule(root_id) orelse continue;
            if (root.moduleEnv()) |root_env| {
                self.cached_module_env = root_env;
                return root_env;
            }
        }

        return null;
    }

    /// Free drained reports with their contained data.
    fn freeDrainedReports(self: *BuildSession, drained: []BuildEnv.DrainedModuleReports) void {
        for (drained) |*entry| {
            self.allocator.free(entry.abs_path);
            // Free the reports themselves
            for (entry.reports) |*report| {
                @constCast(report).deinit();
            }
            self.allocator.free(entry.reports);
        }
        self.allocator.free(drained);
    }
};

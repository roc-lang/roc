//! Syntax checking integration that runs the Roc compiler and converts
//! reports to LSP diagnostics.

const std = @import("std");
const builtin = @import("builtin");
const compile = @import("compile");
const reporting = @import("reporting");
const build_options = @import("build_options");
const CoreCtx = @import("ctx").CoreCtx;
const Allocator = std.mem.Allocator;
const base = @import("base");
const can = @import("can");
const eval = @import("eval");
const types = @import("types");

const Diagnostics = @import("diagnostics.zig");
const uri_util = @import("uri.zig");
const compiled_builtins = @import("compiled_builtins");
const scope_map = @import("scope_map.zig");
const BuildSession = @import("build_session.zig").BuildSession;
const cir_queries = @import("cir_queries.zig");
const CirVisitor = @import("cir_visitor.zig").CirVisitor;
const VisitAction = @import("cir_visitor.zig").VisitAction;
const module_lookup = @import("module_lookup.zig");
const completion_context = @import("completion/context.zig");
const completion_builtins = @import("completion/builtins.zig");
const completion_builder = @import("completion/builder.zig");
const BuildEnvHandle = @import("build_env_handle.zig").BuildEnvHandle;
const doc_comments = @import("doc_comments.zig");
const rename_rules = @import("rename.zig");
const code_action = @import("code_action.zig");
const source_symbols = @import("source_symbols.zig");

const BuildEnv = compile.BuildEnv;
const CacheManager = compile.CacheManager;
const roc_target = @import("roc_target");
const CacheConfig = compile.CacheConfig;
const ModuleEnv = can.ModuleEnv;
const CIR = can.CIR;
const Region = base.Region;

pub const DebugFlags = @import("debug.zig").DebugFlags;

/// Errors that can occur while preparing the syntax check build environment.
pub const SyntaxBuildEnvError = Allocator.Error || std.Io.Dir.RealPathFileAllocError || eval.BuiltinModules.InitError;
/// Errors that can occur while preparing a document for syntax checking.
pub const SyntaxPrepareDocumentError = SyntaxBuildEnvError;
/// Errors that can occur while checking syntax for a document.
pub const SyntaxCheckError = SyntaxPrepareDocumentError || error{WriteFailed};
/// Errors that can occur while answering syntax-backed LSP queries.
pub const SyntaxQueryError = SyntaxPrepareDocumentError || error{WriteFailed};

/// The name of a failed syntax query, for request handlers that log it and
/// answer the client with an empty result. Allocation failure propagates instead.
pub fn queryFailureName(err: SyntaxQueryError) Allocator.Error![]const u8 {
    return switch (err) {
        error.OutOfMemory => error.OutOfMemory,
        error.AccessDenied,
        error.AntivirusInterference,
        error.BadPathName,
        error.BuiltinArtifactVersionMismatch,
        error.Canceled,
        error.CorruptArtifact,
        error.CorruptBuiltinArtifact,
        error.CorruptEmbeddedBuiltins,
        error.DeviceBusy,
        error.FileBusy,
        error.FileNotFound,
        error.FileSystem,
        error.FileTooBig,
        error.InputOutput,
        error.IsDir,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NoDevice,
        error.NoSpaceLeft,
        error.NotDir,
        error.OperationUnsupported,
        error.PathAlreadyExists,
        error.PermissionDenied,
        error.PipeBusy,
        error.ProcessFdQuotaExceeded,
        error.StaleEmbeddedBuiltins,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.Unexpected,
        error.UnrecognizedVolume,
        error.WriteFailed,
        => |other| @errorName(other),
    };
}

const MethodOwnerLookup = struct {
    owner: CIR.Statement.Idx,
    type_ident: base.Ident.Idx,
    origin_module: base.ModuleIdentity.Idx,
    builtin_origin: bool,
};

fn statementTypeAnno(module_env: *const ModuleEnv, statement: CIR.Statement) ?CIR.TypeAnno.Idx {
    return switch (statement) {
        .s_decl => |decl| if (decl.anno) |anno_idx| module_env.store.getAnnotation(anno_idx).anno else null,
        .s_var => |var_stmt| if (var_stmt.anno) |anno_idx| module_env.store.getAnnotation(anno_idx).anno else null,
        .s_var_uninitialized => |var_stmt| if (var_stmt.anno) |anno_idx| module_env.store.getAnnotation(anno_idx).anno else null,
        inline .s_type_anno, .s_alias_decl, .s_nominal_decl => |type_anno| type_anno.anno,
        .s_reassign,
        .s_crash,
        .s_dbg,
        .s_expr,
        .s_expect,
        .s_for,
        .s_while,
        .s_infinite_loop,
        .s_breakable_loop,
        .s_break,
        .s_return,
        .s_import,
        .s_where_alias_decl,
        .s_type_var_alias,
        .s_runtime_error,
        => null,
    };
}

/// The type annotation an alias or nominal declaration introduces; null for
/// every other statement.
fn typeDeclAnno(stmt: CIR.Statement) ?CIR.TypeAnno.Idx {
    return switch (stmt) {
        .s_alias_decl => |a| a.anno,
        .s_nominal_decl => |n| n.anno,
        .s_decl,
        .s_var,
        .s_var_uninitialized,
        .s_reassign,
        .s_crash,
        .s_dbg,
        .s_expr,
        .s_expect,
        .s_for,
        .s_while,
        .s_infinite_loop,
        .s_breakable_loop,
        .s_break,
        .s_return,
        .s_import,
        .s_where_alias_decl,
        .s_type_anno,
        .s_type_var_alias,
        .s_runtime_error,
        => null,
    };
}

/// Unwraps `result`; on allocation failure records it in `oom` and yields
/// null, for queries that report "nothing found" as null.
/// Blake3 hash of a document's text, identifying the content a build saw.
fn contentHash(text: []const u8) [32]u8 {
    var hash: [32]u8 = undefined;
    std.crypto.hash.Blake3.hash(text, &hash, .{});
    return hash;
}

fn dupeDiagnostics(allocator: Allocator, diagnostics: []const Diagnostics.Diagnostic) Allocator.Error![]Diagnostics.Diagnostic {
    const copy = try allocator.dupe(Diagnostics.Diagnostic, diagnostics);
    var copied: usize = 0;
    errdefer {
        for (copy[0..copied]) |diag| allocator.free(diag.message);
        allocator.free(copy);
    }
    for (copy) |*diag| {
        diag.message = try allocator.dupe(u8, diag.message);
        copied += 1;
    }
    return copy;
}

fn freeDiagnostics(allocator: Allocator, diagnostics: []Diagnostics.Diagnostic) void {
    for (diagnostics) |diag| allocator.free(diag.message);
    allocator.free(diagnostics);
}

fn noteOom(oom: *?Allocator.Error, result: anytype) ?@typeInfo(@TypeOf(result)).error_union.payload {
    return result catch |err| {
        oom.* = err;
        return null;
    };
}

/// Runs BuildEnv-backed syntax/type checks and converts reports to LSP diagnostics.
pub const SyntaxChecker = struct {
    allocator: std.mem.Allocator,
    std_io: std.Io,
    mutex: std.Io.Mutex = std.Io.Mutex.init,
    /// Current build environment owned by the live check path.
    build_env: ?*BuildEnvHandle = null,
    /// Previous successful BuildEnv kept for module lookups (e.g., semantic tokens).
    /// This is swapped with build_env after each successful build.
    previous_build_env: ?*BuildEnvHandle = null,
    /// Snapshot of the most recent successful build per module (kept for completions).
    snapshot_envs: std.StringHashMapUnmanaged(*BuildEnvHandle) = .{},
    /// Pre-published Builtin module reused by each fresh LSP BuildEnv.
    builtin_modules: ?*eval.BuiltinModules = null,
    /// Content hash of the last text built for each absolute document path,
    /// used to skip rebuilding unchanged documents. Keys are owned.
    content_hashes: std.StringHashMapUnmanaged([32]u8) = .{},
    /// Absolute workspace root from LSP initialize (`rootUri`), used to prefer
    /// `{workspace_root}/main.roc` for package-alias resolution.
    workspace_root: ?[]u8 = null,
    /// URIs for which we last published a non-empty diagnostic set. Used to
    /// emit empty clears when those diagnostics are no longer valid.
    published_diagnostic_uris: std.StringHashMapUnmanaged(void) = .{},
    root_owned_publication: bool = false,
    /// Consumed watch inputs and exact target path from the latest completed
    /// check, held until the server takes ownership.
    check_inputs: ?CheckInputs = null,
    after_resolution: @FieldType(BuildEnv, "after_resolution") = null,
    /// Each checked URI of an open document, exactly as the client spelled it,
    /// mapped to the absolute path the build knows that document's module by.
    /// Diagnostics and locations for a path go to the client under these URIs:
    /// a URI rebuilt from the path can spell the same file differently (percent
    /// encoding, drive-letter case, a symlinked directory), and the client keys
    /// its documents by the exact string. Kept in check order, so the URI a
    /// location query picks for a file open under several URIs is deterministic.
    /// Keys and values are owned.
    client_document_paths: std.StringArrayHashMapUnmanaged([]u8) = .empty,
    cache_config: CacheConfig,
    log_file: ?std.Io.File = null,
    debug: DebugFlags,

    // Owner tags used for BuildEnvHandle debugging.
    const owner_build = "build_env";
    const owner_previous = "previous_build_env";
    const owner_snapshot = "snapshot";
    const owner_semantic_tokens = "semantic_tokens";
    pub const CheckError = SyntaxCheckError;
    pub const QueryError = SyntaxQueryError;

    const DocumentIdentity = struct {
        absolute_path: [:0]u8,
        content_hash: [32]u8,

        fn deinit(self: *DocumentIdentity, allocator: Allocator) void {
            allocator.free(self.absolute_path);
        }
    };

    const DocumentBuild = struct {
        checker: *SyntaxChecker,
        identity: ?DocumentIdentity,
        session: ?BuildSession,
        handle: *BuildEnvHandle,
        env: *BuildEnv,
        absolute_path: []const u8,
        build_succeeded: bool,
        has_reports: bool,
        reused: bool,

        fn deinit(self: *DocumentBuild) void {
            if (self.session) |*session| {
                session.deinit();
            }
            if (self.identity) |*identity| {
                identity.deinit(self.checker.allocator);
            }
            self.checker.allocator.free(self.absolute_path);
        }

        fn getModuleEnv(self: *DocumentBuild) ?*ModuleEnv {
            if (self.reused) {
                return self.checker.getModuleEnvByPathInEnv(self.env, self.absolute_path);
            }
            if (self.session) |*s| {
                return s.getModuleEnv();
            }
            return null;
        }
    };

    fn isCompilerOwnedBuiltin(self: *const SyntaxChecker, path: []const u8) bool {
        const filename = std.fs.path.basename(path);
        if (!std.mem.eql(u8, filename, "Builtin.roc")) return false;
        if (self.cache_config.getModuleCacheDir(self.allocator)) |cache_dir| {
            defer self.allocator.free(cache_dir);
            const builtin_cache_path = std.fs.path.join(self.allocator, &.{ cache_dir, "Builtin.roc" }) catch return false;
            defer self.allocator.free(builtin_cache_path);
            return std.mem.eql(u8, path, builtin_cache_path);
        } else |_| {}
        return false;
    }

    pub fn init(allocator: std.mem.Allocator, std_io: std.Io, debug: DebugFlags, log_file: ?std.Io.File) SyntaxChecker {
        var cache_config = CacheConfig{ .roc_ctx = CoreCtx.default(allocator, allocator, std_io) };
        if (builtin.is_test) {
            cache_config.enabled = false;
        }

        return .{
            .allocator = allocator,
            .std_io = std_io,
            .cache_config = cache_config,
            .debug = debug,
            .log_file = log_file,
        };
    }

    pub fn deinit(self: *SyntaxChecker) void {
        if (self.check_inputs) |taken| taken.deinit(self.allocator);
        // Release live handles first, then snapshots.
        // Handles guarantee the BuildEnv is freed exactly once.
        if (self.build_env) |handle| {
            handle.release(owner_build);
            self.build_env = null;
        }
        if (self.previous_build_env) |handle| {
            handle.release(owner_previous);
            self.previous_build_env = null;
        }

        self.clearSnapshots();

        // Free hashmap allocations
        self.snapshot_envs.deinit(self.allocator);

        if (self.workspace_root) |root| {
            self.allocator.free(root);
            self.workspace_root = null;
        }
        self.clearPublishedDiagnosticUris();
        self.published_diagnostic_uris.deinit(self.allocator);

        for (self.client_document_paths.keys(), self.client_document_paths.values()) |uri, path| {
            self.allocator.free(uri);
            self.allocator.free(path);
        }
        self.client_document_paths.deinit(self.allocator);

        if (self.builtin_modules) |builtin_modules| {
            builtin_modules.deinit();
            self.allocator.destroy(builtin_modules);
            self.builtin_modules = null;
        }

        var hash_keys = self.content_hashes.keyIterator();
        while (hash_keys.next()) |key| self.allocator.free(key.*);
        self.content_hashes.deinit(self.allocator);
    }

    /// Compiler-consumed input observations from one check, paired with the
    /// exact target path the check built. That path identifies the target's
    /// buffer-backed input without another filesystem probe.
    pub const CheckInputs = struct {
        target_path: [:0]const u8,
        inputs: []const compile.watch_inputs.Input,

        pub fn deinit(self: CheckInputs, allocator: Allocator) void {
            allocator.free(self.target_path);
            compile.watch_inputs.deinit(allocator, self.inputs);
        }
    };

    /// The server publishes the union of active-root contributions itself.
    /// Transfer ownership of the latest completed check's `CheckInputs` to the caller.
    pub fn takeCheckInputs(self: *SyntaxChecker) ?CheckInputs {
        const taken = self.check_inputs;
        self.check_inputs = null;
        return taken;
    }

    pub fn setRootOwnedPublication(self: *SyntaxChecker) void {
        self.root_owned_publication = true;
    }

    fn clearPublishedDiagnosticUris(self: *SyntaxChecker) void {
        var it = self.published_diagnostic_uris.keyIterator();
        while (it.next()) |key| {
            self.allocator.free(key.*);
        }
        self.published_diagnostic_uris.clearRetainingCapacity();
    }

    /// Test helper: record a URI as having published non-empty diagnostics.
    ///
    /// Not gated on `builtin.is_test` (unlike `getDocumentForTesting` in server.zig):
    /// the LSP integration harness runs as a plain executable (`addExecutable`, not
    /// `addTest`), so `builtin.is_test` is false there and such a guard would make
    /// this helper silently inert for the integration specs that rely on it.
    pub fn seedPublishedDiagnosticUriForTesting(self: *SyntaxChecker, uri: []const u8) Allocator.Error!void {
        const owned = try self.allocator.dupe(u8, uri);
        const gop = try self.published_diagnostic_uris.getOrPut(self.allocator, owned);
        if (gop.found_existing) self.allocator.free(owned);
    }

    /// Test helper: whether a URI is tracked as having published non-empty diagnostics.
    /// See `seedPublishedDiagnosticUriForTesting` for why this isn't gated on `builtin.is_test`.
    pub fn hasPublishedDiagnosticUriForTesting(self: *SyntaxChecker, uri: []const u8) bool {
        return self.published_diagnostic_uris.contains(uri);
    }

    /// Forget a document the client closed. Its URI no longer names its file, so
    /// diagnostics and locations for that file go to a URI built from the path.
    pub fn closeDocument(self: *SyntaxChecker, uri: []const u8) void {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        const removed = self.client_document_paths.fetchOrderedRemove(uri) orelse return;
        self.allocator.free(removed.key);
        self.allocator.free(removed.value);
    }

    /// Record that the client names the document at `absolute_path` by `uri`.
    fn recordClientDocument(self: *SyntaxChecker, uri: []const u8, absolute_path: []const u8) Allocator.Error!void {
        if (self.client_document_paths.getPtr(uri)) |path| {
            if (std.mem.eql(u8, path.*, absolute_path)) return;
            const owned_path = try self.allocator.dupe(u8, absolute_path);
            self.allocator.free(path.*);
            path.* = owned_path;
            return;
        }

        const owned_uri = try self.allocator.dupe(u8, uri);
        errdefer self.allocator.free(owned_uri);
        const owned_path = try self.allocator.dupe(u8, absolute_path);
        errdefer self.allocator.free(owned_path);
        try self.client_document_paths.put(self.allocator, owned_uri, owned_path);
    }

    /// The URI to give the client for the file at `absolute_path`: the first URI
    /// the client opened it under, or one built from the path when it isn't open.
    fn uriForPath(self: *const SyntaxChecker, absolute_path: []const u8) Allocator.Error![]u8 {
        for (self.client_document_paths.keys(), self.client_document_paths.values()) |uri, path| {
            if (std.mem.eql(u8, path, absolute_path)) return self.allocator.dupe(u8, uri);
        }
        return uri_util.pathToUri(self.allocator, absolute_path);
    }

    /// Append a publish of `diagnostics` for every URI the client opened the
    /// file at `absolute_path` under, or for a URI built from the path when it
    /// isn't open. Takes ownership of `diagnostics`.
    fn appendPathPublishes(
        self: *SyntaxChecker,
        publish_list: *std.ArrayList(Diagnostics.PublishDiagnostics),
        absolute_path: []const u8,
        diagnostics: []Diagnostics.Diagnostic,
    ) Allocator.Error!void {
        errdefer freeDiagnostics(self.allocator, diagnostics);

        // `diagnostics` itself goes to the first URI; every later URI gets a copy.
        var first_uri: ?[]const u8 = null;
        for (self.client_document_paths.keys(), self.client_document_paths.values()) |uri, path| {
            if (!std.mem.eql(u8, path, absolute_path)) continue;
            if (first_uri == null) {
                first_uri = uri;
                continue;
            }
            const copy = try dupeDiagnostics(self.allocator, diagnostics);
            errdefer freeDiagnostics(self.allocator, copy);
            const owned_uri = try self.allocator.dupe(u8, uri);
            errdefer self.allocator.free(owned_uri);
            try publish_list.append(self.allocator, .{ .uri = owned_uri, .diagnostics = copy });
        }

        const uri = if (first_uri) |client_uri|
            try self.allocator.dupe(u8, client_uri)
        else
            try uri_util.pathToUri(self.allocator, absolute_path);
        errdefer self.allocator.free(uri);
        try publish_list.append(self.allocator, .{ .uri = uri, .diagnostics = diagnostics });
    }

    fn updateWorkspaceRoot(self: *SyntaxChecker, workspace_root: ?[]const u8) Allocator.Error!void {
        if (self.workspace_root) |old| {
            self.allocator.free(old);
            self.workspace_root = null;
        }
        if (workspace_root) |root| {
            self.workspace_root = try self.allocator.dupe(u8, root);
        }
    }

    fn documentIdentityFromText(self: *SyntaxChecker, uri: []const u8, text: []const u8) std.mem.Allocator.Error!DocumentIdentity {
        const path = try uri_util.uriToPath(self.allocator, uri);
        defer self.allocator.free(path);

        const absolute_path: [:0]u8 = std.Io.Dir.cwd().realPathFileAlloc(self.std_io, path, self.allocator) catch
            try self.allocator.dupeSentinel(u8, path, 0);

        return .{
            .absolute_path = absolute_path,
            .content_hash = contentHash(text),
        };
    }

    fn matchingBuildEnvHandle(self: *SyntaxChecker, absolute_path: []const u8, content_hash: [32]u8) ?*BuildEnvHandle {
        if (self.build_env) |handle| {
            if (handle.matchesDocumentContent(absolute_path, content_hash)) {
                return handle;
            }
        }

        if (self.snapshot_envs.get(absolute_path)) |handle| {
            if (handle.matchesDocumentContent(absolute_path, content_hash)) {
                return handle;
            }
        }

        if (self.previous_build_env) |handle| {
            if (handle.matchesDocumentContent(absolute_path, content_hash)) {
                return handle;
            }
        }

        return null;
    }

    fn documentHasReports(_: *SyntaxChecker, absolute_path: []const u8, drained_reports: ?[]BuildEnv.DrainedModuleReports) bool {
        const drained = drained_reports orelse return true;
        for (drained) |entry| {
            if (std.mem.eql(u8, entry.abs_path, absolute_path) and entry.reports.len > 0) {
                return true;
            }
        }
        return false;
    }

    fn prepareDocumentBuild(self: *SyntaxChecker, uri: []const u8, override_text: ?[]const u8) SyntaxPrepareDocumentError!DocumentBuild {
        var identity: ?DocumentIdentity = if (override_text) |text|
            try self.documentIdentityFromText(uri, text)
        else
            null;
        errdefer if (identity) |*document| document.deinit(self.allocator);

        if (identity) |document| {
            if (self.matchingBuildEnvHandle(document.absolute_path, document.content_hash)) |handle| {
                const env = handle.envPtr();
                const abs_path = try self.allocator.dupe(u8, document.absolute_path);
                return .{
                    .checker = self,
                    .identity = identity,
                    .session = null,
                    .handle = handle,
                    .env = env,
                    .absolute_path = abs_path,
                    .build_succeeded = documentParsedCleanly(env, document.absolute_path),
                    .has_reports = handle.hasDocumentReports(),
                    .reused = true,
                };
            }
        }

        const path = try uri_util.uriToPath(self.allocator, uri);
        defer self.allocator.free(path);

        if (self.isCompilerOwnedBuiltin(path)) {
            const env_handle = try self.createFreshBuildEnv();
            const env = env_handle.envPtr();
            const abs_path = try self.allocator.dupe(u8, path);
            return .{
                .checker = self,
                .identity = identity,
                .session = null,
                .handle = env_handle,
                .env = env,
                .absolute_path = abs_path,
                .build_succeeded = false,
                .has_reports = false,
                .reused = false,
            };
        }

        const env_handle = try self.createFreshBuildEnv();
        const env = env_handle.envPtr();

        var session = try BuildSession.init(self.allocator, self.std_io, env, uri, override_text, self.workspace_root);
        errdefer session.deinit();

        const has_reports = self.documentHasReports(session.absolute_path, session.drained_reports);

        if (identity) |document| {
            env_handle.setDocumentContent(document.absolute_path, document.content_hash, has_reports) catch |err| {
                self.logDebug(.build, "Failed to record document content: {s}", .{@errorName(err)});
            };
        }

        const abs_path = try self.allocator.dupe(u8, session.absolute_path);
        return .{
            .checker = self,
            .identity = identity,
            .session = session,
            .handle = env_handle,
            .env = env,
            .absolute_path = abs_path,
            .build_succeeded = session.build_succeeded and documentParsedCleanly(env, session.absolute_path),
            .has_reports = has_reports,
            .reused = false,
        };
    }

    /// Check the file referenced by the URI and return diagnostics grouped by URI.
    /// The absolute path of an existing file, or null when it cannot be
    /// resolved.
    fn realAbsolutePath(self: *SyntaxChecker, path: []const u8) std.mem.Allocator.Error!?[:0]u8 {
        return std.Io.Dir.cwd().realPathFileAlloc(self.std_io, path, self.allocator) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.AccessDenied,
            error.AntivirusInterference,
            error.BadPathName,
            error.Canceled,
            error.DeviceBusy,
            error.FileBusy,
            error.FileNotFound,
            error.FileSystem,
            error.FileTooBig,
            error.InputOutput,
            error.IsDir,
            error.NameTooLong,
            error.NetworkNotFound,
            error.NoDevice,
            error.NoSpaceLeft,
            error.NotDir,
            error.OperationUnsupported,
            error.PathAlreadyExists,
            error.PermissionDenied,
            error.PipeBusy,
            error.ProcessFdQuotaExceeded,
            error.SymLinkLoop,
            error.SystemFdQuotaExceeded,
            error.SystemResources,
            error.Unexpected,
            error.UnrecognizedVolume,
            => null,
        };
    }

    /// Drop what was kept for a document the client closed: its last-built
    /// content hash and its completion snapshot, which holds a whole build.
    pub fn forget(self: *SyntaxChecker, uri: []const u8) std.mem.Allocator.Error!void {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        const path = try uri_util.uriToPath(self.allocator, uri);
        defer self.allocator.free(path);
        const abs_path = try self.realAbsolutePath(path);
        defer if (abs_path) |a| self.allocator.free(a);
        const key: []const u8 = abs_path orelse path;

        if (self.content_hashes.fetchRemove(key)) |removed| self.allocator.free(removed.key);
        if (self.snapshot_envs.fetchRemove(key)) |removed| {
            removed.value.release(owner_snapshot);
            self.allocator.free(removed.key);
        }
    }

    /// Check the document and return the diagnostics to publish, grouped by
    /// URI. Once `cancel_request` is set the build is abandoned and this
    /// returns `error.Canceled`, leaving every retained build, content hash,
    /// and published-URI record as it was before the call.
    pub fn check(
        self: *SyntaxChecker,
        uri: []const u8,
        override_text: ?[]const u8,
        workspace_root: ?[]const u8,
        cancel_request: ?*const std.atomic.Value(bool),
    ) CheckError![]Diagnostics.PublishDiagnostics {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        try self.updateWorkspaceRoot(workspace_root);

        const check_path = try uri_util.uriToPath(self.allocator, uri);
        defer self.allocator.free(check_path);

        if (self.isCompilerOwnedBuiltin(check_path)) {
            return try self.allocator.alloc(Diagnostics.PublishDiagnostics, 0);
        }

        // Check if content has changed using hash comparison BEFORE building.
        // This avoids unnecessary rebuilds on focus/blur events. The new hash
        // is recorded only once the build completes, so a canceled build
        // never makes the next check of the same text skip.
        var hashed_path: ?[:0]u8 = null;
        defer if (hashed_path) |a| self.allocator.free(a);
        if (override_text) |text| {
            const path = try uri_util.uriToPath(self.allocator, uri);
            defer self.allocator.free(path);

            hashed_path = try self.realAbsolutePath(path);

            if (hashed_path) |ap| {
                const new_hash = contentHash(text);
                const old_hash = self.content_hashes.get(ap);

                if (old_hash) |existing| {
                    // A URI not yet checked has never been sent this document's
                    // diagnostics, so it needs a build even for unchanged text.
                    if (std.mem.eql(u8, &existing, &new_hash) and self.client_document_paths.contains(uri)) {
                        self.logDebug(.build, "[INCREMENTAL] SKIP rebuild for {s}: content hash unchanged ({x}...)", .{
                            ap,
                            new_hash[0..4].*,
                        });
                        return &[_]Diagnostics.PublishDiagnostics{};
                    }
                    self.logDebug(.build, "[INCREMENTAL] REBUILD {s}: content hash changed ({x}... -> {x}...)", .{
                        ap,
                        existing[0..4].*,
                        new_hash[0..4].*,
                    });
                } else {
                    self.logDebug(.build, "[INCREMENTAL] INITIAL build for {s}: no previous hash (new hash: {x}...)", .{
                        ap,
                        new_hash[0..4].*,
                    });
                }
            }
        }

        const env_handle = try self.createBuildEnv();
        var env_handle_installed = false;
        errdefer if (!env_handle_installed) env_handle.release(owner_build);
        const env = env_handle.envPtr();
        env.setCancelRequest(cancel_request);

        var session = try BuildSession.init(self.allocator, self.std_io, env, uri, override_text, self.workspace_root);
        defer session.deinit();
        // The flag is reused for later checks, which this build, once
        // retained for queries, must not observe.
        env.setCancelRequest(null);

        self.installBuildEnv(env_handle);
        env_handle_installed = true;
        if (hashed_path) |ap| {
            const entry = try self.content_hashes.getOrPut(self.allocator, ap);
            if (!entry.found_existing) {
                entry.key_ptr.* = self.allocator.dupe(u8, ap) catch |err| {
                    self.content_hashes.removeByPtr(entry.key_ptr);
                    return err;
                };
            }
            entry.value_ptr.* = contentHash(override_text.?);
        }

        if (self.check_inputs) |old| old.deinit(self.allocator);
        self.check_inputs = null;
        {
            const inputs = try env.collectWatchInputStates();
            errdefer compile.watch_inputs.deinit(self.allocator, inputs);
            self.check_inputs = .{
                .target_path = try self.allocator.dupeSentinel(u8, session.absolute_path, 0),
                .inputs = inputs,
            };
        }

        const absolute_path = session.absolute_path;
        try self.recordClientDocument(uri, absolute_path);

        if (override_text) |text| {
            env_handle.setDocumentContent(absolute_path, contentHash(text), self.documentHasReports(absolute_path, session.drained_reports)) catch |err| {
                self.logDebug(.build, "Failed to record document content: {s}", .{@errorName(err)});
            };
        }

        var publish_list: std.ArrayList(Diagnostics.PublishDiagnostics) = .empty;
        errdefer {
            for (publish_list.items) |*set| set.deinit(self.allocator);
            publish_list.deinit(self.allocator);
        }
        if (session.drained_reports) |drained_reports| {
            // if the build succeeded, consider snapshotting the BuildEnv for completions
            if (self.shouldSnapshotBuild(env, session.absolute_path, drained_reports)) {
                try self.storeSnapshotEnv(env_handle, session.absolute_path);
            }
            for (drained_reports) |entry| {
                const mapped_path = if (entry.abs_path.len == 0) session.absolute_path else entry.abs_path;

                var diags: std.ArrayList(Diagnostics.Diagnostic) = .empty;
                errdefer {
                    for (diags.items) |diag| {
                        self.allocator.free(diag.message);
                    }
                    diags.deinit(self.allocator);
                }

                for (entry.reports) |*rep| {
                    const report = rep.*;
                    //we don't deinit here because BuildSession will free later

                    if (self.shouldSuppressReport(report)) continue;

                    const diag = try self.reportToDiagnostic(report);
                    try diags.append(self.allocator, diag);
                }
                //we also don't don't deinit the entries because buildSession will free them
                //self.allocator.free(entry.reports);

                try self.appendPathPublishes(&publish_list, mapped_path, try diags.toOwnedSlice(self.allocator));
            }

            if (publish_list.items.len == 0) {
                try publish_list.append(self.allocator, .{
                    .uri = try self.allocator.dupe(u8, uri),
                    .diagnostics = &.{},
                });
            }

            try self.finishDiagnosticPublishes(&publish_list, uri);
            return publish_list.toOwnedSlice(self.allocator);
        } else {
            // No reports drained, return a diagnostic showing the failure to get diagnostics
            try publish_list.append(self.allocator, .{
                .uri = try self.allocator.dupe(u8, uri),
                .diagnostics = try self.allocator.dupe(Diagnostics.Diagnostic, &.{
                    .{
                        .range = .{
                            .start = .{ .line = 0, .character = 0 },
                            .end = .{ .line = 0, .character = 1 },
                        },
                        .severity = reporting.Severity.fatal.toLspSeverity(),
                        .source = "roc",
                        .message = try std.fmt.allocPrint(self.allocator, "Failed to retrieve diagnostics for {s}", .{absolute_path}),
                    },
                }),
            });
            try self.finishDiagnosticPublishes(&publish_list, uri);
            return publish_list.toOwnedSlice(self.allocator);
        }
    }

    fn publishListContainsUri(publish_list: *const std.ArrayList(Diagnostics.PublishDiagnostics), uri: []const u8) bool {
        for (publish_list.items) |set| {
            if (std.mem.eql(u8, set.uri, uri)) return true;
        }
        return false;
    }

    fn publishListHasDiagnostics(publish_list: *const std.ArrayList(Diagnostics.PublishDiagnostics), uri: []const u8) bool {
        for (publish_list.items) |set| {
            if (set.diagnostics.len > 0 and std.mem.eql(u8, set.uri, uri)) return true;
        }
        return false;
    }

    /// Ensure the checked URI is published, clear stale URIs from prior publishes,
    /// and refresh the set of URIs that currently have non-empty diagnostics.
    fn finishDiagnosticPublishes(
        self: *SyntaxChecker,
        publish_list: *std.ArrayList(Diagnostics.PublishDiagnostics),
        checked_uri: []const u8,
    ) Allocator.Error!void {
        if (!publishListContainsUri(publish_list, checked_uri)) {
            try publish_list.append(self.allocator, .{
                .uri = try self.allocator.dupe(u8, checked_uri),
                .diagnostics = &.{},
            });
        }

        // Every URI that had diagnostics last time and is not published now
        // gets an empty set, which clears it in the editor. In server sessions,
        // root ownership and stale clearing are external.
        if (!self.root_owned_publication) {
            var it = self.published_diagnostic_uris.keyIterator();
            while (it.next()) |prev| {
                if (!publishListContainsUri(publish_list, prev.*)) {
                    const stale_uri = try self.allocator.dupe(u8, prev.*);
                    errdefer self.allocator.free(stale_uri);
                    try publish_list.append(self.allocator, .{
                        .uri = stale_uri,
                        .diagnostics = &.{},
                    });
                }
            }
        }

        // Keep the URIs that still have diagnostics, so a document whose
        // errors persist across edits keeps its owned key.
        var keys = self.published_diagnostic_uris.keyIterator();
        while (keys.next()) |key| {
            if (publishListHasDiagnostics(publish_list, key.*)) continue;
            const owned = key.*;
            self.published_diagnostic_uris.removeByPtr(key);
            self.allocator.free(owned);
        }
        for (publish_list.items) |set| {
            if (set.diagnostics.len == 0) continue;
            const gop = try self.published_diagnostic_uris.getOrPut(self.allocator, set.uri);
            if (gop.found_existing) continue;
            gop.key_ptr.* = self.allocator.dupe(u8, set.uri) catch |err| {
                self.published_diagnostic_uris.removeByPtr(gop.key_ptr);
                return err;
            };
        }
    }

    /// Discard diagnostic and checked-feature reuse after a dependency changes
    /// or an independent document closes. All handles can contain shared inputs.
    pub fn invalidateDocument(self: *SyntaxChecker) Allocator.Error!void {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);
        var keys = self.content_hashes.keyIterator();
        while (keys.next()) |key| self.allocator.free(key.*);
        self.content_hashes.clearRetainingCapacity();
        self.clearSnapshots();
        if (self.previous_build_env) |handle| {
            handle.release(owner_previous);
            self.previous_build_env = null;
        }
        if (self.build_env) |handle| {
            handle.release(owner_build);
            self.build_env = null;
        }
    }

    /// Creates a fresh BuildEnv for a new build.
    /// The previous build_env is moved to previous_build_env for module lookups.
    fn createFreshBuildEnv(self: *SyntaxChecker) SyntaxBuildEnvError!*BuildEnvHandle {
        const handle = try self.createBuildEnv();
        self.installBuildEnv(handle);
        return handle;
    }

    /// Make `handle`, created by `createBuildEnv`, the current build_env.
    /// The current one becomes previous_build_env for module lookups.
    fn installBuildEnv(self: *SyntaxChecker, handle: *BuildEnvHandle) void {
        if (self.previous_build_env) |old_prev| {
            old_prev.release(owner_previous);
            self.previous_build_env = null;
        }

        // Move build_env to previous_build_env, transferring ownership tag.
        if (self.build_env) |current| {
            current.retain(owner_previous);
            current.release(owner_build);
            self.previous_build_env = current;
        }
        self.build_env = handle;
    }

    /// Create a fresh BuildEnv owned under `owner_build` but not yet
    /// installed. previous_build_env is released first, since installing
    /// the new one replaces it, so at most two builds are retained while
    /// this one runs.
    fn createBuildEnv(self: *SyntaxChecker) SyntaxBuildEnvError!*BuildEnvHandle {
        self.logDebug(.build, "createBuildEnv: prev_build_env={any} build_env={any}", .{ self.previous_build_env != null, self.build_env != null });

        if (self.previous_build_env) |old_prev| {
            old_prev.release(owner_previous);
            self.previous_build_env = null;
        }

        // Create a fresh BuildEnv. The LSP reuses one pre-published Builtin
        // across checks; each BuildEnv borrows it and never deinitializes it.
        const cwd = try std.Io.Dir.cwd().realPathFileAlloc(self.std_io, ".", self.allocator);
        errdefer self.allocator.free(cwd);
        const builtin_modules = try self.sharedBuiltinModules();
        var env = BuildEnv.initBorrowingBuiltinModules(
            self.allocator,
            .single_threaded,
            1,
            roc_target.RocTarget.detectNative(),
            cwd,
            self.std_io,
            builtin_modules,
            // A check has no runtime consumer.
            .boxy,
        );
        errdefer env.deinit();
        env.compiler_version = build_options.compiler_compatibility_id;
        env.source_pin_version = @import("compiler_version").compiler_version;
        env.setFinalizeExecutableArtifacts(false);
        env.after_resolution = self.after_resolution;

        if (self.cache_config.enabled) {
            const cache_manager = try self.allocator.create(CacheManager);
            cache_manager.* = CacheManager.init(self.allocator, self.cache_config, CoreCtx.default(self.allocator, self.allocator, self.std_io));
            env.setCacheManager(cache_manager);
        }

        const debug_handles = self.debug.build or self.debug.syntax or self.debug.server;
        return BuildEnvHandle.create(self.allocator, env, cwd, owner_build, debug_handles);
    }

    fn sharedBuiltinModules(self: *SyntaxChecker) (Allocator.Error || eval.BuiltinModules.InitError)!*eval.BuiltinModules {
        if (self.builtin_modules) |builtin_modules| return builtin_modules;

        const builtin_modules = try self.allocator.create(eval.BuiltinModules);
        errdefer self.allocator.destroy(builtin_modules);

        builtin_modules.* = try eval.BuiltinModules.init(self.allocator, self.std_io);
        self.builtin_modules = builtin_modules;
        return builtin_modules;
    }

    fn shouldSnapshotBuild(self: *SyntaxChecker, env: *BuildEnv, absolute_path: []const u8, drained: []BuildEnv.DrainedModuleReports) bool {
        // Check if module was processed - if not, don't snapshot
        if (self.getModuleEnvByPathInEnv(env, absolute_path) == null) {
            return false;
        }

        // Check for any error-level reports for this file - warnings/info are OK to snapshot
        for (drained) |entry| {
            if (std.mem.eql(u8, entry.abs_path, absolute_path)) {
                for (entry.reports) |report| {
                    if (report.severity.isError()) return false;
                }
            }
        }

        // Module processed with no reports → snapshot
        return true;
    }

    fn storeSnapshotEnv(self: *SyntaxChecker, env_handle: *BuildEnvHandle, absolute_path: []const u8) std.mem.Allocator.Error!void {
        self.logDebug(.completion, "storeSnapshotEnv: path={s}", .{absolute_path});
        if (self.snapshot_envs.fetchRemove(absolute_path)) |removed| {
            self.logDebug(.completion, "storeSnapshotEnv: replacing existing snapshot", .{});
            removed.value.release(owner_snapshot);
            self.allocator.free(removed.key);
        }

        const owned_path = try self.allocator.dupe(u8, absolute_path);
        self.snapshot_envs.put(self.allocator, owned_path, env_handle) catch |err| {
            self.allocator.free(owned_path);
            return err;
        };
        env_handle.retain(owner_snapshot);
        self.logDebug(.completion, "storeSnapshotEnv: stored snapshot count={d}", .{self.snapshot_envs.count()});
    }

    fn clearSnapshots(self: *SyntaxChecker) void {
        // Collect all handles and keys before clearing the map so we can
        // release snapshot ownership without mutating the map mid-iteration.
        const count = self.snapshot_envs.count();
        var envs: std.ArrayListUnmanaged(*BuildEnvHandle) = .empty;
        defer envs.deinit(self.allocator);
        var keys: std.ArrayListUnmanaged([]const u8) = .empty;
        defer keys.deinit(self.allocator);

        // Pre-reserve so the appends below cannot fail. If reserving fails we
        // fall back to releasing each entry as we iterate; this still avoids
        // leaking the handle refcount and key on OOM.
        const reserved = blk: {
            envs.ensureTotalCapacity(self.allocator, count) catch break :blk false;
            keys.ensureTotalCapacity(self.allocator, count) catch break :blk false;
            break :blk true;
        };

        if (!reserved) {
            // OOM path: release/free directly while iterating, then clear.
            var it = self.snapshot_envs.iterator();
            while (it.next()) |entry| {
                entry.value_ptr.*.release(owner_snapshot);
                self.allocator.free(entry.key_ptr.*);
            }
            self.snapshot_envs.clearRetainingCapacity();
            return;
        }

        var it = self.snapshot_envs.iterator();
        while (it.next()) |entry| {
            envs.appendAssumeCapacity(entry.value_ptr.*);
            keys.appendAssumeCapacity(entry.key_ptr.*);
        }

        // Clear the map FIRST so snapshot ownership is only represented by handles.
        self.snapshot_envs.clearRetainingCapacity();

        // Now release all handles (with empty snapshot_envs map)
        for (envs.items) |handle| {
            handle.release(owner_snapshot);
        }

        // Free all keys
        for (keys.items) |key| {
            self.allocator.free(key);
        }
    }

    /// Get the BuildEnv that should be used for module lookups (semantic tokens, etc.).
    /// Prefers the current build_env if it has modules, otherwise falls back to previous_build_env.
    pub fn getModuleLookupEnv(self: *SyntaxChecker) ?*BuildEnv {
        const handle = self.getModuleLookupHandle() orelse return null;
        return handle.envPtr();
    }

    /// The handle owning `getModuleLookupEnv`'s env.
    fn getModuleLookupHandle(self: *SyntaxChecker) ?*BuildEnvHandle {
        // Prefer current build_env if it exists and has modules
        if (self.build_env) |handle| {
            if (handle.envPtr().hasCompiledModules()) {
                return handle;
            }
        }
        // Fall back to previous_build_env
        return self.previous_build_env;
    }

    /// Get the cached snapshot BuildEnv for completions.
    /// Returns the first available snapshot env if any exist.
    pub fn getSnapshotEnv(self: *SyntaxChecker) ?*BuildEnv {
        var it = self.snapshot_envs.iterator();
        if (it.next()) |entry| {
            return entry.value_ptr.*.envPtr();
        }
        return null;
    }

    /// Look up a ModuleEnv by its file path from the cached BuildEnv.
    /// Returns null if no matching module is found.
    pub fn getModuleEnvByPath(self: *SyntaxChecker, path: []const u8) ?*ModuleEnv {
        const env = self.getModuleLookupEnv() orelse return null;
        return self.getModuleEnvByPathInEnv(env, path);
    }

    /// Return checked CIR only when a retained build was produced from these
    /// exact document bytes.
    pub const CheckedModule = struct {
        module_env: *ModuleEnv,
        handle: *BuildEnvHandle,

        pub fn deinit(self: CheckedModule) void {
            self.handle.release(owner_semantic_tokens);
        }
    };

    pub fn getCheckedModuleForDocument(
        self: *SyntaxChecker,
        uri: []const u8,
        text: []const u8,
    ) Allocator.Error!?CheckedModule {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        var document = try self.documentIdentityFromText(uri, text);
        defer document.deinit(self.allocator);

        const handle = self.matchingBuildEnvHandle(document.absolute_path, document.content_hash) orelse return null;
        const module_env = self.getModuleEnvByPathInEnv(handle.envPtr(), document.absolute_path) orelse return null;
        handle.retain(owner_semantic_tokens);
        return .{ .module_env = module_env, .handle = handle };
    }

    /// Look up a ModuleEnv by its file path from a specific BuildEnv.
    /// Whether the document's module was built from a parse with no syntax
    /// errors. A module whose parse recovered past an error has a partial
    /// CIR, which handlers that rewrite the document must not answer from.
    fn documentParsedCleanly(env: *BuildEnv, path: []const u8) bool {
        const module_state = env.findModuleByPath(path) orelse return false;
        return module_state.moduleEnv() != null and !module_state.has_syntax_errors;
    }

    fn getModuleEnvByPathInEnv(_: *SyntaxChecker, env: *BuildEnv, path: []const u8) ?*ModuleEnv {
        const module_state = env.findModuleByPath(path) orelse return null;
        return module_state.moduleEnv();
    }

    fn reportToDiagnostic(self: *SyntaxChecker, rep: reporting.Report) (Allocator.Error || error{WriteFailed})!Diagnostics.Diagnostic {
        const range = rangeFromReport(rep);
        var writer: std.Io.Writer.Allocating = .init(self.allocator);
        defer writer.deinit();
        try reporting.renderReportToLsp(&rep, &writer.writer, reporting.ReportingConfig.initLsp());
        const message = writer.toOwnedSlice() catch return error.OutOfMemory;

        self.logDebug(.syntax, "report: {s}", .{rep.title});

        return .{
            .range = range,
            .severity = rep.severity.toLspSeverity(),
            .source = "roc",
            .message = message,
        };
    }

    fn rangeFromReport(rep: reporting.Report) Diagnostics.Range {
        if (rep.getRegionInfo()) |region| {
            // Convert the original source bytes, never the visible diagnostic
            // text: escaping a control must not move its editor highlight.
            for (rep.document.elements.items) |element| {
                const source, const first_line = switch (element) {
                    .source_code_region => |display| .{ display.line_text, display.start_line },
                    .source_code_with_underlines => |underlines| if (underlines.underline_regions.len > 0)
                        .{ underlines.display_region.line_text, underlines.display_region.start_line }
                    else
                        continue,
                    .source_code_multi_region => |multi| if (multi.regions.len > 0)
                        .{ multi.source, @as(u32, 1) }
                    else
                        continue,
                    .text,
                    .annotated,
                    .line_break,
                    .indent,
                    .space,
                    .horizontal_rule,
                    .annotation_start,
                    .annotation_end,
                    .raw,
                    .reflowing_text,
                    .link,
                    .vertical_stack,
                    .horizontal_concat,
                    .source_location,
                    => continue,
                };
                return .{
                    .start = reportPosition(source, first_line, region.start_line_idx, region.start_col_idx),
                    .end = reportPosition(source, first_line, region.end_line_idx, region.end_col_idx),
                };
            }
        }
        return .{ .start = .{ .line = 0, .character = 0 }, .end = .{ .line = 0, .character = 0 } };
    }

    fn reportPosition(source: []const u8, first_line: u32, line: u32, column: u32) Diagnostics.Position {
        var lines = std.mem.splitScalar(u8, source, '\n');
        var current = first_line;
        while (lines.next()) |text| : (current += 1) {
            if (current == line) return .{
                .line = saturatingMinusOne(line),
                .character = pos.byteOffsetToUtf16Column(text, saturatingMinusOne(column)),
            };
        }
        // Reports can point immediately past the available source at EOF.
        return .{ .line = saturatingMinusOne(line), .character = 0 };
    }

    fn saturatingMinusOne(value: u32) u32 {
        return if (value == 0) 0 else value - 1;
    }

    fn logDebug(self: *SyntaxChecker, kind: enum { build, syntax, completion }, comptime fmt: []const u8, args: anytype) void {
        const enabled = switch (kind) {
            .build => self.debug.build,
            .syntax => self.debug.syntax,
            .completion => self.debug.completion,
        };
        if (!enabled) return;
        var log_file = self.log_file orelse return;
        var buffer: [256]u8 = undefined;
        const msg = std.fmt.bufPrint(&buffer, fmt, args) catch return;
        log_file.writeStreamingAll(self.std_io, msg) catch return;
        log_file.writeStreamingAll(self.std_io, "\n") catch {};
        log_file.sync(self.std_io) catch {};
    }

    /// Temporary suppression to avoid noisy name-not-in-scope diagnostics from BuildEnv.
    fn shouldSuppressReport(_: *SyntaxChecker, rep: reporting.Report) bool {
        if (!std.mem.startsWith(u8, rep.title, "Name Not In Scope")) return false;

        const disallowed = [_][]const u8{ "Stderr", "Stdin", "Stdout" };
        return reportContainsAny(rep, &disallowed);
    }

    fn reportContainsAny(rep: reporting.Report, needles: []const []const u8) bool {
        var idx: usize = 0;
        while (rep.document.getElement(idx)) |element| : (idx += 1) {
            if (elementContainsAny(element, needles)) return true;
        }
        return false;
    }

    fn elementContainsAny(element: reporting.DocumentElement, needles: []const []const u8) bool {
        switch (element) {
            .text => |t| return textHasAny(t, needles),
            .annotated => |a| return textHasAny(a.content, needles),
            inline .raw, .reflowing_text, .link => |r| return textHasAny(r, needles),
            inline .vertical_stack, .horizontal_concat => |stack| {
                for (stack) |el| if (elementContainsAny(el, needles)) return true;
            },
            .source_code_region => |region| return textHasAny(region.line_text, needles),
            .source_code_multi_region => |multi| return textHasAny(multi.source, needles),
            .source_code_with_underlines => |with_underlines| return textHasAny(with_underlines.display_region.line_text, needles),
            .source_location => {},
            .line_break,
            .indent,
            .space,
            .horizontal_rule,
            .annotation_start,
            .annotation_end,
            => {},
        }
        return false;
    }

    fn textHasAny(text: []const u8, needles: []const []const u8) bool {
        for (needles) |needle| {
            if (std.mem.find(u8, text, needle) != null) return true;
        }
        return false;
    }

    /// Range in LSP coordinates
    // LspRange moved to cir_queries.zig
    pub const LspRange = cir_queries.LspRange;

    /// Result of a hover query containing type information
    pub const HoverResult = struct {
        type_str: []u8,
        range: ?LspRange,
    };

    /// Result of a definition query containing location information
    pub const DefinitionResult = struct {
        uri: []const u8,
        range: LspRange,
        origin_selection_range: ?LspRange = null,

        pub fn deinit(self: DefinitionResult, allocator: std.mem.Allocator) void {
            allocator.free(self.uri);
        }
    };

    /// Get type information at a specific position in a document.
    /// Returns the type as a formatted string, or null if no type info is available.
    pub fn getTypeAtPosition(
        self: *SyntaxChecker,
        uri: []const u8,
        override_text: ?[]const u8,
        line: u32,
        character: u32,
    ) QueryError!?HoverResult {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        var build = try self.prepareDocumentBuild(uri, override_text);
        defer build.deinit();

        const env = build.env;

        self.logDebug(.build, "hover: document {s} reused={}", .{ build.absolute_path, build.reused });

        if (!build.build_succeeded) {
            self.logDebug(.build, "hover: build unavailable for {s}", .{build.absolute_path});
            return null;
        }

        // Get module environment
        const module_env = build.getModuleEnv() orelse return null;

        // Convert LSP position (0-based line/col) to byte offset
        // LSP uses 0-based line and UTF-16 code units for character
        const target_offset = pos.positionToOffset(module_env, line, character) orelse return null;

        // Find the expression at this position
        const result = cir_queries.findTypeAtOffset(module_env, target_offset) orelse return null;

        // Prefer lookup expression semantics when hovering over identifiers in
        // calls (e.g. `multiply(…)`): callers expect the callee's function type
        // and docs, not the enclosing call expression's return type.
        var lookup_result_opt = cir_queries.findLookupNoWiderThan(module_env, target_offset, result.region);
        if (lookup_result_opt == null and result.region.start.offset != target_offset) {
            lookup_result_opt = cir_queries.findLookupNoWiderThan(module_env, result.region.start.offset, result.region);
        }

        var hover_type_var = if (lookup_result_opt) |lookup_result|
            lookup_result.typeVar()
        else
            result.type_var;

        if (lookup_result_opt) |lookup_result| {
            switch (lookup_result) {
                .expr => |lookup_expr_idx| {
                    const lookup_expr = module_env.store.getSourceExpr(lookup_expr_idx);
                    if (lookup_expr == .e_method_call) {
                        const method_call = lookup_expr.e_method_call;
                        const receiver_type_var = ModuleEnv.varFrom(method_call.receiver);
                        if (resolveMethodOwnerForLookup(module_env, receiver_type_var)) |method_owner| {
                            if (findMethodQualifiedIdent(module_env, method_owner.owner, method_call.method_name)) |qualified_ident| {
                                if (findTypeForQualifiedIdent(module_env, qualified_ident)) |method_type_var| {
                                    hover_type_var = method_type_var;
                                }
                            }
                        }
                    } else if (lookup_expr == .e_dispatch_call) {
                        const method_call = lookup_expr.e_dispatch_call;
                        const receiver_type_var = ModuleEnv.varFrom(method_call.receiver);
                        if (resolveMethodOwnerForLookup(module_env, receiver_type_var)) |method_owner| {
                            if (findMethodQualifiedIdent(module_env, method_owner.owner, method_call.method_name)) |qualified_ident| {
                                if (findTypeForQualifiedIdent(module_env, qualified_ident)) |method_type_var| {
                                    hover_type_var = method_type_var;
                                }
                            }
                        }
                    }
                },
                .field_access => {},
            }
        }

        // Format the type as a string
        var type_writer = try module_env.initTypeWriter();
        defer type_writer.deinit();

        try type_writer.write(hover_type_var, .one_line);
        const type_str = type_writer.get();

        // Extract documentation for the definition/pattern at this location.
        // When we already have a lookup expression, resolve directly to avoid
        // region/offset ambiguity around delimiters.
        const documentation = if (lookup_result_opt) |lookup_result|
            try self.resolveDocForLookup(env, build.handle, module_env, build.absolute_path, lookup_result, hover_type_var)
        else
            try self.findDocumentationForDeclarationName(env, build.handle, module_env, target_offset, hover_type_var);

        defer if (documentation) |doc| self.allocator.free(doc);

        // Create markdown-formatted output with type and optional documentation
        const markdown = if (documentation) |doc|
            try std.fmt.allocPrint(self.allocator, "{s}\n\n```roc\n{s}\n```", .{ doc, type_str })
        else
            try std.fmt.allocPrint(self.allocator, "```roc\n{s}\n```", .{type_str});

        // Convert the region back to LSP positions
        const range = cir_queries.regionToRange(module_env, result.region);

        return HoverResult{
            .type_str = markdown,
            .range = range,
        };
    }

    /// Documentation of the declaration whose name is at `offset`: a binding
    /// (see `bindingDoc`) or a type declaration's header.
    fn findDocumentationForDeclarationName(
        self: *SyntaxChecker,
        env: *BuildEnv,
        handle: *BuildEnvHandle,
        module_env: *ModuleEnv,
        offset: u32,
        type_var: types.Var,
    ) Allocator.Error!?[]const u8 {
        const source = module_env.common.source;
        const store = &module_env.store;

        for (try handle.scopeBindings(module_env)) |binding| {
            if (cir_queries.regionContainsOffset(store.getPatternRegion(binding.pattern_idx), offset)) {
                return try self.bindingDoc(env, module_env, binding.owner, type_var);
            }
        }

        for (store.sliceStatements(module_env.all_statements)) |stmt_idx| {
            const stmt = store.getSourceStatement(stmt_idx);
            const header = switch (stmt) {
                .s_alias_decl => |alias| alias.header,
                .s_nominal_decl => |nominal| nominal.header,
                .s_decl,
                .s_var,
                .s_var_uninitialized,
                .s_reassign,
                .s_crash,
                .s_dbg,
                .s_expr,
                .s_expect,
                .s_for,
                .s_while,
                .s_infinite_loop,
                .s_breakable_loop,
                .s_break,
                .s_return,
                .s_import,
                .s_where_alias_decl,
                .s_type_anno,
                .s_type_var_alias,
                .s_runtime_error,
                => continue,
            };
            if (cir_queries.regionContainsOffset(store.getRegionAt(@fromBackingInt(@backingInt(header))), offset)) {
                return try doc_comments.extractDocForStatement(self.allocator, source, store, stmt, stmt_idx);
            }
        }

        return null;
    }

    /// Documentation of a binding of type `type_var`: the doc comment of the
    /// declaration that owns it, or, when it has none, the doc comment of the
    /// declaration of its checked type.
    fn bindingDoc(
        self: *SyntaxChecker,
        env: *BuildEnv,
        module_env: *ModuleEnv,
        owner: scope_map.Binding.Owner,
        type_var: types.Var,
    ) Allocator.Error!?[]const u8 {
        if (try doc_comments.extractDocForBinding(self.allocator, module_env.common.source, &module_env.store, owner)) |doc| return doc;
        return try self.findTypeDeclarationDoc(env, module_env, type_var);
    }

    /// Documentation of the alias or nominal type declaration that `type_var`
    /// resolves to, read from the module that declares it.
    fn findTypeDeclarationDoc(self: *SyntaxChecker, env: *BuildEnv, module_env: *ModuleEnv, type_var: types.Var) Allocator.Error!?[]const u8 {
        const type_owner = resolveMethodOwnerForLookup(module_env, type_var) orelse return null;
        const owner_env = methodOwnerModuleEnv(env, module_env, type_owner) orelse return null;
        const owner_store = &owner_env.store;
        return try doc_comments.extractDocForStatement(
            self.allocator,
            owner_env.common.source,
            owner_store,
            owner_store.getSourceStatement(type_owner.owner),
            type_owner.owner,
        );
    }

    /// Resolve documentation for a local lookup, external lookup, or attached
    /// method dispatch. A looked-up value whose declaration has no doc comment
    /// shows the doc comment of its type's declaration.
    fn resolveDocForLookup(
        self: *SyntaxChecker,
        env: *BuildEnv,
        handle: *BuildEnvHandle,
        module_env: *ModuleEnv,
        doc_path: []const u8,
        lookup_result: cir_queries.LookupResult,
        type_var: types.Var,
    ) Allocator.Error!?[]const u8 {
        const expr_idx = switch (lookup_result) {
            .expr => |idx| idx,
            .field_access => return null,
        };
        const expr = module_env.store.getSourceExpr(expr_idx);

        const expr_tag = std.meta.activeTag(expr);
        if (expr_tag == .e_lookup_local) {
            const lookup = expr.e_lookup_local;
            for (try handle.scopeBindings(module_env)) |binding| {
                if (binding.pattern_idx == lookup.pattern_idx) {
                    return try self.bindingDoc(env, module_env, binding.owner, type_var);
                }
            }
            return null;
        }
        if (expr_tag == .e_lookup_external) {
            const lookup = expr.e_lookup_external;
            const target_env = importedEnvForImport(env, module_env, doc_path, lookup.module_idx) orelse return null;
            return try findDocForValueNode(self.allocator, target_env, lookup.target_node_idx) orelse
                try self.findTypeDeclarationDoc(env, module_env, type_var);
        }
        if (expr_tag == .e_lookup_associated_resolved) {
            const resolved = expr.e_lookup_associated_resolved;
            const target_env = moduleEnvForIdentity(env, module_env, resolved.module_identity) orelse return null;
            return try doc_comments.extractDocForDef(self.allocator, target_env.common.source, &target_env.store, target_env.store.getDef(resolved.target_def_idx)) orelse
                try self.findTypeDeclarationDoc(env, module_env, type_var);
        }
        if (expr_tag == .e_dispatch_call) {
            const method_call = expr.e_dispatch_call;
            return try self.findMethodDoc(env, module_env, method_call.receiver, method_call.method_name);
        }
        if (expr_tag == .e_method_call) {
            const method_call = expr.e_method_call;
            return try self.findMethodDoc(env, module_env, method_call.receiver, method_call.method_name);
        }
        return null;
    }

    /// Resolve a source declaration owner for method lookup from a receiver type var.
    ///
    /// This follows aliases/nominal wrappers so hover can map `value.method()` to
    /// the `(owner statement, method_ident)` entries in `method_idents`.
    fn resolveMethodOwnerForLookup(module_env: *ModuleEnv, type_var: types.Var) ?MethodOwnerLookup {
        const resolved = module_env.types.resolveVar(type_var);
        const content = resolved.desc.content;
        // Aliases carry a nominal ident that can participate in method_idents lookup.
        if (std.meta.activeTag(content) == .alias) {
            const source_decl = content.alias.source_decl.toOptional() orelse return null;
            return .{
                .owner = @fromBackingInt(@intCast(source_decl)),
                .type_ident = content.alias.ident.ident_idx,
                .origin_module = content.alias.origin_module,
                .builtin_origin = content.alias.source_decl.originIsBuiltin(),
            };
        }
        if (std.meta.activeTag(content) != .structure or std.meta.activeTag(content.structure) != .nominal_type) return null;
        const nominal = content.structure.nominal_type;
        const source_decl = nominal.sourceDeclOptional() orelse return null;
        return .{
            .owner = @fromBackingInt(@intCast(source_decl)),
            .type_ident = nominal.ident.ident_idx,
            .origin_module = nominal.origin_module,
            .builtin_origin = nominal.originIsBuiltin(),
        };
    }

    fn findMethodQualifiedIdent(
        module_env: *ModuleEnv,
        owner: CIR.Statement.Idx,
        method_ident: base.Ident.Idx,
    ) ?base.Ident.Idx {
        return module_env.lookupMethodIdentForOwnerConst(owner, method_ident);
    }

    fn findTypeForQualifiedIdent(module_env: *ModuleEnv, qualified_ident: base.Ident.Idx) ?types.Var {
        const pattern_idx = findPatternForQualifiedIdent(module_env, qualified_ident) orelse return null;
        return ModuleEnv.varFrom(pattern_idx);
    }

    fn findPatternForQualifiedIdent(module_env: *ModuleEnv, qualified_ident: base.Ident.Idx) ?CIR.Pattern.Idx {
        const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
        for (defs_slice) |def_idx| {
            const def = module_env.store.getDef(def_idx);
            const ident_idx = module_lookup.extractIdentFromPattern(&module_env.store, def.pattern) orelse continue;

            if (ident_idx.eql(qualified_ident)) {
                return def.pattern;
            }
        }

        const statements_slice = module_env.store.sliceStatements(module_env.all_statements);
        for (statements_slice) |stmt_idx| {
            const stmt = module_env.store.getSourceStatement(stmt_idx);
            const pattern_idx = module_lookup.getDeclarationPattern(stmt) orelse continue;

            const ident_idx = module_lookup.extractIdentFromPattern(&module_env.store, pattern_idx) orelse continue;

            if (ident_idx.eql(qualified_ident)) {
                return pattern_idx;
            }
        }

        return null;
    }

    /// Documentation of the method `method_name` (an ident in `module_env`)
    /// that a call on `receiver` dispatches to, read from the declaration of
    /// the receiver's checked nominal type.
    fn findMethodDoc(
        self: *SyntaxChecker,
        env: *BuildEnv,
        module_env: *ModuleEnv,
        receiver: CIR.Expr.Idx,
        method_name: base.Ident.Idx,
    ) Allocator.Error!?[]const u8 {
        const method_owner = resolveMethodOwnerForLookup(module_env, ModuleEnv.varFrom(receiver)) orelse return null;
        const owner_env = methodOwnerModuleEnv(env, module_env, method_owner) orelse return null;
        const owner_method_name = owner_env.common.findIdentFrom(&module_env.common, method_name) orelse return null;
        const qualified_ident = owner_env.lookupMethodIdentForOwnerConst(method_owner.owner, owner_method_name) orelse return null;
        return try findDocForQualifiedIdent(self.allocator, owner_env, qualified_ident);
    }

    /// The checked environment of the module declaring a method owner.
    fn methodOwnerModuleEnv(env: *BuildEnv, module_env: *ModuleEnv, method_owner: MethodOwnerLookup) ?*ModuleEnv {
        if (method_owner.builtin_origin) return env.builtin_modules.builtin_module.env;
        return moduleEnvForIdentity(env, module_env, method_owner.origin_module);
    }

    /// The checked environment of the module `module_env` names by `identity`.
    fn moduleEnvForIdentity(env: *BuildEnv, module_env: *ModuleEnv, identity: base.ModuleIdentity.Idx) ?*ModuleEnv {
        if (identity == module_env.selfModuleIdentity()) return module_env;
        const target_hash = module_env.moduleIdentityHash(identity);
        const builtin_env = env.builtin_modules.builtin_module.env;
        if (builtin_env.contentIdentityHash()) |builtin_hash| {
            if (std.mem.eql(u8, builtin_hash, target_hash)) return builtin_env;
        }
        const mod_state = findModuleByContentIdentity(env, target_hash) orelse return null;
        return mod_state.moduleEnv();
    }

    /// Documentation of the value an exposed-value node names: a def, or a
    /// name bound by destructuring in a def's pattern.
    fn findDocForValueNode(allocator: Allocator, module_env: *ModuleEnv, value_node: u32) Allocator.Error!?[]const u8 {
        const source = module_env.common.source;
        const store = &module_env.store;
        const node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(value_node));
        if (store.nodes.get(node_idx).tag == .def) {
            const def_idx: CIR.Def.Idx = @fromBackingInt(value_node);
            return try doc_comments.extractDocForDef(allocator, source, store, store.getDef(def_idx));
        }

        const binder: CIR.Pattern.Idx = @fromBackingInt(value_node);
        var binders: std.ArrayList(CIR.Pattern.Idx) = .empty;
        defer binders.deinit(allocator);
        var binder_scratch: std.ArrayList(CIR.Pattern.Idx) = .empty;
        defer binder_scratch.deinit(allocator);
        for (store.sliceDefs(module_env.all_defs)) |def_idx| {
            const def = store.getDef(def_idx);
            binders.clearRetainingCapacity();
            try can.DependencyGraph.appendPatternBinders(module_env, def.pattern, &binders, &binder_scratch, allocator);
            if (std.mem.findScalar(CIR.Pattern.Idx, binders.items, binder) != null) {
                return try doc_comments.extractDocForDef(allocator, source, store, def);
            }
        }
        return null;
    }

    /// Find documentation for a specific qualified identifier in a module.
    fn findDocForQualifiedIdent(allocator: Allocator, module_env: *ModuleEnv, qualified_ident: base.Ident.Idx) Allocator.Error!?[]const u8 {
        const source = module_env.common.source;
        const store = &module_env.store;

        // Search defs first.
        const defs_slice = store.sliceDefs(module_env.all_defs);
        for (defs_slice) |def_idx| {
            const def = store.getDef(def_idx);
            const ident_idx = module_lookup.extractIdentFromPattern(store, def.pattern) orelse continue;

            if (ident_idx.eql(qualified_ident)) {
                return try doc_comments.extractDocForDef(allocator, source, store, def);
            }
        }

        // Fall back to statements.
        const statements_slice = store.sliceStatements(module_env.all_statements);
        for (statements_slice) |stmt_idx| {
            const stmt = store.getSourceStatement(stmt_idx);
            if (std.meta.activeTag(stmt) != .s_decl) continue;
            const pattern_idx = stmt.s_decl.pattern;

            const ident_idx = module_lookup.extractIdentFromPattern(store, pattern_idx) orelse continue;

            if (ident_idx.eql(qualified_ident)) {
                return try doc_comments.extractDocForStatement(allocator, source, store, stmt, stmt_idx);
            }
        }

        return null;
    }

    /// Get definition location at a specific position in a document.
    /// Returns the location where the symbol is defined, or null if not found.
    pub fn getDefinitionAtPosition(
        self: *SyntaxChecker,
        uri: []const u8,
        override_text: ?[]const u8,
        line: u32,
        character: u32,
    ) QueryError!?DefinitionResult {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        var build = try self.prepareDocumentBuild(uri, override_text);
        defer build.deinit();

        if (!build.build_succeeded) {
            self.logDebug(.build, "definition: build unavailable for {s}", .{build.absolute_path});
            return null;
        }

        // Get module environment
        const module_env = build.getModuleEnv() orelse return null;

        // Convert LSP position to byte offset
        const target_offset = pos.positionToOffset(module_env, line, character) orelse return null;

        // Find the definition at this position
        var oom: ?Allocator.Error = null;
        const result = self.findDefinitionAtOffset(build.env, module_env, build.absolute_path, target_offset, uri, &oom) orelse {
            if (oom) |e| return e;
            return null;
        };

        return result;
    }

    // positionToOffset moved to position.zig

    // regionToRange moved to cir_queries module

    /// Find the definition location for the expression at the given byte offset.
    /// Looks for lookups (e_lookup_local, e_lookup_external) and returns the definition location.
    fn findDefinitionAtOffset(self: *SyntaxChecker, build_env: *BuildEnv, module_env: *ModuleEnv, doc_path: []const u8, target_offset: u32, current_uri: []const u8, oom: *?Allocator.Error) ?DefinitionResult {
        if (cir_queries.findWriteAtOffset(module_env, target_offset)) |write| {
            const range = cir_queries.declarationNameRegion(module_env, write.pattern_idx) orelse return null;
            const uri_copy = noteOom(oom, self.allocator.dupe(u8, current_uri)) orelse return null;
            return DefinitionResult{ .uri = uri_copy, .range = range };
        }

        var best_lookup: ?cir_queries.LookupResult = null;

        // Iterate through all definitions
        const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
        for (defs_slice) |def_idx| {
            const def = module_env.store.getDef(def_idx);

            // Check type annotation on this definition
            if (def.annotation) |anno_idx| {
                const annotation = module_env.store.getAnnotation(anno_idx);
                if (self.findTypeAnnoAtOffset(build_env, module_env, doc_path, current_uri, annotation.anno, target_offset, oom)) |result| {
                    return result;
                }
            }

            const expr_idx = def.expr;
            const expr_node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(@backingInt(expr_idx)));
            const expr_region = module_env.store.getRegionAt(expr_node_idx);

            if (cir_queries.regionContainsOffset(expr_region, target_offset)) {
                // First check for type annotations in nested blocks
                if (self.findTypeAnnoInExpr(build_env, module_env, doc_path, expr_idx, target_offset, current_uri, oom)) |result| {
                    return result;
                }
                // Then search for lookup expressions
                if (cir_queries.findLookupAtOffset(module_env, target_offset)) |found| {
                    best_lookup = found;
                }
            }
        }

        const file_deps = module_env.file_dependencies.items();
        for (file_deps) |dep| {
            if (cir_queries.regionContainsOffset(dep.region(), target_offset)) {
                const path_text = module_env.getString(dep.relative_path);
                const doc_dir = std.fs.path.dirname(doc_path) orelse "";
                const target_path = noteOom(oom, std.fs.path.resolve(self.allocator, &.{ doc_dir, path_text })) orelse return null;
                defer self.allocator.free(target_path);

                const target_uri = noteOom(oom, self.uriForPath(target_path)) orelse return null;

                const origin_range = cir_queries.regionToRange(module_env, dep.region());

                return DefinitionResult{
                    .uri = target_uri,
                    .range = .{
                        .start_line = 0,
                        .start_col = 0,
                        .end_line = 0,
                        .end_col = 0,
                    },
                    .origin_selection_range = origin_range,
                };
            }
        }

        // Iterate through all statements to check imports
        const statements_slice = module_env.store.sliceStatements(module_env.all_statements);
        for (statements_slice) |stmt_idx| {
            const stmt = module_env.store.getSourceStatement(stmt_idx);

            // Handle import statements specially - navigate to the imported module or exposed item
            if (stmt == .s_import) {
                const import_stmt = stmt.s_import;
                const import_node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(@backingInt(stmt_idx)));
                const import_region = module_env.store.getRegionAt(import_node_idx);

                if (cir_queries.regionContainsOffset(import_region, target_offset)) {
                    const import_name = module_env.getIdentText(import_stmt.module_name_tok);
                    const target_env = build_env.importedModuleEnv(doc_path, import_name) orelse return null;

                    // On an exposed item, go to the declaration import
                    // resolution selected for it.
                    for (module_env.store.sliceExposedItems(import_stmt.exposes)) |exposed_item_idx| {
                        const exposed_node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(@backingInt(exposed_item_idx)));
                        if (cir_queries.regionContainsOffset(module_env.store.getRegionAt(exposed_node_idx), target_offset)) {
                            const target_node = module_env.store.getExposedItem(exposed_item_idx).target orelse return null;
                            return self.declarationLocation(build_env, module_env, current_uri, target_env, declarationNodeRegion(target_env, target_node), oom);
                        }
                    }

                    return self.moduleLocation(build_env, module_env, current_uri, target_env, oom);
                }
            }

            // Check type annotations in statements
            const maybe_type_anno = statementTypeAnno(module_env, stmt);

            if (maybe_type_anno) |type_anno_idx| {
                if (self.findTypeAnnoAtOffset(build_env, module_env, doc_path, current_uri, type_anno_idx, target_offset, oom)) |result| {
                    return result;
                }
            }

            const stmt_parts = module_lookup.getStatementParts(stmt);

            if (stmt_parts.expr) |expr_idx| {
                const expr_node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(@backingInt(expr_idx)));
                const expr_region = module_env.store.getRegionAt(expr_node_idx);

                if (cir_queries.regionContainsOffset(expr_region, target_offset)) {
                    if (cir_queries.findLookupAtOffset(module_env, target_offset)) |found| {
                        best_lookup = found;
                    }
                }
            }

            if (stmt_parts.expr2) |expr_idx| {
                const expr_node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(@backingInt(expr_idx)));
                const expr_region = module_env.store.getRegionAt(expr_node_idx);

                if (cir_queries.regionContainsOffset(expr_region, target_offset)) {
                    if (cir_queries.findLookupAtOffset(module_env, target_offset)) |found| {
                        best_lookup = found;
                    }
                }
            }
        }

        // If we found a lookup expression, resolve it to a definition
        if (best_lookup) |lookup_result| {
            const expr_idx = switch (lookup_result) {
                .expr => |idx| idx,
                .field_access => return null,
            };
            const expr = module_env.store.getSourceExpr(expr_idx);
            const expr_tag = std.meta.activeTag(expr);
            if (expr_tag == .e_lookup_local) {
                const lookup = expr.e_lookup_local;
                // Get the pattern's region - that's where it's defined
                const pattern_node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(@backingInt(lookup.pattern_idx)));
                const def_region = module_env.store.getRegionAt(pattern_node_idx);
                const range = cir_queries.regionToRange(module_env, def_region) orelse return null;
                const uri_copy = noteOom(oom, self.allocator.dupe(u8, current_uri)) orelse return null;
                return DefinitionResult{
                    .uri = uri_copy,
                    .range = range,
                };
            }
            if (expr_tag == .e_lookup_external) {
                const lookup = expr.e_lookup_external;
                const target_env = importedEnvForImport(build_env, module_env, doc_path, lookup.module_idx) orelse return null;

                // On the qualifier (`List` in `List.len`), go to the type that
                // declares the value, or to the module when no type does.
                const region_text = module_env.getSource(lookup.region);
                if (std.mem.findScalarLast(u8, region_text, '.')) |dot_pos| {
                    if (target_offset < lookup.region.start.offset + @as(u32, @intCast(dot_pos))) {
                        if (owningTypeDeclaration(target_env, lookup.target_node_idx)) |owner| {
                            return self.declarationLocation(build_env, module_env, current_uri, target_env, target_env.store.getStatementRegion(owner), oom);
                        }
                        return self.moduleLocation(build_env, module_env, current_uri, target_env, oom);
                    }
                }

                return self.declarationLocation(build_env, module_env, current_uri, target_env, declarationNodeRegion(target_env, lookup.target_node_idx), oom);
            }
            if (expr_tag == .e_lookup_associated_resolved) {
                const resolved = expr.e_lookup_associated_resolved;
                const target_env = moduleEnvForIdentity(build_env, module_env, resolved.module_identity) orelse return null;
                const def = target_env.store.getDef(resolved.target_def_idx);
                return self.declarationLocation(build_env, module_env, current_uri, target_env, target_env.store.getPatternRegion(def.pattern), oom);
            }
            if (expr_tag == .e_method_call) {
                const method_call = expr.e_method_call;
                if (!cir_queries.regionContainsOffset(method_call.method_name_region, target_offset)) return null;
                return self.findMethodDefinition(build_env, module_env, method_call.receiver, method_call.method_name, current_uri, oom);
            }
            if (expr_tag == .e_dispatch_call) {
                const method_call = expr.e_dispatch_call;
                if (!cir_queries.regionContainsOffset(method_call.method_name_region, target_offset)) return null;
                return self.findMethodDefinition(build_env, module_env, method_call.receiver, method_call.method_name, current_uri, oom);
            }
            return null;
        }

        // Check for tag expression or pattern (e.g. `WaitingForInit` in pattern `WaitingForInit =>` or expr `WaitingForInit`)
        if (cir_queries.findTagAtOffset(module_env, target_offset)) |tag_ref| {
            return self.findTagDefinition(build_env, module_env, doc_path, tag_ref, current_uri, oom);
        }

        return null;
    }

    /// Find the definition of the method a method call (`receiver.method()`)
    /// dispatches to, using the receiver's checked nominal type: its declaring
    /// module and declaration locate the method table entry for `method_name`.
    fn findMethodDefinition(
        self: *SyntaxChecker,
        build_env: *BuildEnv,
        module_env: *ModuleEnv,
        receiver: CIR.Expr.Idx,
        method_name: base.Ident.Idx,
        current_uri: []const u8,
        oom: *?Allocator.Error,
    ) ?DefinitionResult {
        const method_owner = resolveMethodOwnerForLookup(module_env, ModuleEnv.varFrom(receiver)) orelse return null;
        const owner_env = methodOwnerModuleEnv(build_env, module_env, method_owner) orelse return null;
        const owner_method_name = owner_env.common.findIdentFrom(&module_env.common, method_name) orelse return null;
        const qualified_ident = owner_env.lookupMethodIdentForOwnerConst(method_owner.owner, owner_method_name) orelse return null;
        const pattern_idx = findPatternForQualifiedIdent(owner_env, qualified_ident) orelse return null;
        return self.declarationLocation(build_env, module_env, current_uri, owner_env, owner_env.store.getPatternRegion(pattern_idx), oom);
    }

    /// The location of `region` in `target_env`'s source file.
    fn declarationLocation(
        self: *SyntaxChecker,
        build_env: *BuildEnv,
        module_env: *ModuleEnv,
        current_uri: []const u8,
        target_env: *ModuleEnv,
        region: Region,
        oom: *?Allocator.Error,
    ) ?DefinitionResult {
        const range = cir_queries.regionToRange(target_env, region) orelse return null;
        const uri = self.moduleSourceUri(build_env, module_env, current_uri, target_env, oom) orelse return null;
        return DefinitionResult{ .uri = uri, .range = range };
    }

    /// The URI of the file holding `target_env`'s source: the open document,
    /// the cached copy of the embedded Builtin source, or the module's file.
    fn moduleSourceUri(
        self: *SyntaxChecker,
        build_env: *BuildEnv,
        module_env: *ModuleEnv,
        current_uri: []const u8,
        target_env: *ModuleEnv,
        oom: *?Allocator.Error,
    ) ?[]u8 {
        if (target_env == module_env) return noteOom(oom, self.allocator.dupe(u8, current_uri));
        if (target_env == build_env.builtin_modules.builtin_module.env) return self.builtinSourceUri(oom);
        const target_hash = target_env.contentIdentityHash() orelse return null;
        const target_mod_state = findModuleByContentIdentity(build_env, target_hash) orelse return null;
        return noteOom(oom, self.uriForPath(target_mod_state.path));
    }

    /// The region of a declaration node: the name a value definition (or a
    /// destructuring binder) binds, or a type declaration statement.
    fn declarationNodeRegion(module_env: *ModuleEnv, decl_node: u32) Region {
        const store = &module_env.store;
        const node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(decl_node));
        const tag = store.nodes.get(node_idx).tag;
        if (tag == .def) return store.getPatternRegion(store.getDef(@fromBackingInt(decl_node)).pattern);
        if (tag == .statement_nominal_decl or tag == .statement_alias_decl) return store.getStatementRegion(@fromBackingInt(decl_node));
        return store.getPatternRegion(@fromBackingInt(decl_node));
    }

    /// The start of `target_env`'s source file.
    fn moduleLocation(
        self: *SyntaxChecker,
        build_env: *BuildEnv,
        module_env: *ModuleEnv,
        current_uri: []const u8,
        target_env: *ModuleEnv,
        oom: *?Allocator.Error,
    ) ?DefinitionResult {
        const uri = self.moduleSourceUri(build_env, module_env, current_uri, target_env, oom) orelse return null;
        return DefinitionResult{ .uri = uri, .range = .{ .start_line = 0, .start_col = 0, .end_line = 0, .end_col = 0 } };
    }

    /// The type declaration whose associated items include the value
    /// definition `value_node`, if any.
    fn owningTypeDeclaration(module_env: *ModuleEnv, value_node: u32) ?CIR.Statement.Idx {
        const store = &module_env.store;
        const node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(value_node));
        if (store.nodes.get(node_idx).tag != .def) return null;
        const def = store.getDef(@fromBackingInt(value_node));
        const ident = module_lookup.extractIdentFromPattern(store, def.pattern) orelse return null;
        for (module_env.method_idents.entries.items()) |entry| {
            if (entry.value.eql(ident)) return entry.key.owner;
        }
        return null;
    }

    /// The checked environment `module_env`'s import `import_idx` resolved to.
    fn importedEnvForImport(env: *BuildEnv, module_env: *ModuleEnv, doc_path: []const u8, import_idx: CIR.Import.Idx) ?*ModuleEnv {
        const import_name = module_env.common.getString(module_env.imports.imports.items()[@backingInt(import_idx)]);
        return env.importedModuleEnv(doc_path, import_name);
    }

    const TagOriginInfo = struct {
        origin_module: base.ModuleIdentity.Idx,
        source_decl: types.SourceDecl,
    };

    fn resolveTagOrigin(module_env: *ModuleEnv, type_var: types.Var) ?TagOriginInfo {
        const resolved = module_env.types.resolveVar(type_var);
        const content = resolved.desc.content;
        switch (content) {
            .alias => |alias| {
                return .{
                    .origin_module = alias.origin_module,
                    .source_decl = alias.source_decl,
                };
            },
            .structure => |flat| switch (flat) {
                .nominal_type => |nominal| {
                    return .{
                        .origin_module = nominal.origin_module,
                        .source_decl = nominal.source.sourceDecl(),
                    };
                },
                .fn_pure,
                .fn_effectful,
                .fn_unbound,
                .record,
                .tuple,
                .empty_record,
                .tag_union,
                .empty_tag_union,
                => return null,
            },
            .flex,
            .rigid,
            .field_presence,
            .err,
            => return null,
        }
    }

    fn findModuleByContentIdentity(env: *BuildEnv, target_hash: *const [32]u8) ?*compile.coordinator.ModuleState {
        const coord = env.coordinator orelse return null;
        var pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            for (pkg.modules.items) |*mod| {
                if (mod.moduleEnv()) |mod_env| {
                    if (mod_env.contentIdentityHash()) |hash| {
                        if (std.mem.eql(u8, hash, target_hash)) {
                            return mod;
                        }
                    }
                }
            }
        }
        return null;
    }

    fn findTagInTypeAnno(store: *const can.NodeStore, common: *const base.CommonEnv, type_anno_idx: CIR.TypeAnno.Idx, tag_name: []const u8) ?Region {
        switch (store.typeAnnoKind(type_anno_idx)) {
            .tag_union => {
                const tu = store.typeAnnoView(type_anno_idx).tag_union.decode();
                const tags_slice = store.sliceTypeAnnos(tu.tags);
                for (tags_slice) |tag_idx| {
                    const tag = store.typeAnnoAs(tag_idx, .tag);
                    if (tag != null) {
                        const name = common.idents.getText(tag.?.name);
                        if (std.mem.eql(u8, name, tag_name)) {
                            return store.getTypeAnnoRegion(tag_idx);
                        }
                    }
                }
                if (tu.ext) |ext_idx| {
                    if (findTagInTypeAnno(store, common, ext_idx, tag_name)) |r| return r;
                }
            },
            .tag => {
                const t = store.typeAnnoView(type_anno_idx).tag.decode();
                const name = common.idents.getText(t.name);
                if (std.mem.eql(u8, name, tag_name)) {
                    return store.getTypeAnnoRegion(type_anno_idx);
                }
            },
            .apply,
            .rigid_var,
            .rigid_var_lookup,
            .underscore,
            .lookup,
            .tuple,
            .record,
            .@"fn",
            .parens,
            .malformed,
            => {},
        }
        return null;
    }

    fn findTagInModuleEnv(mod_env: *ModuleEnv, tag_name: []const u8) ?Region {
        const statements_slice = mod_env.store.sliceStatements(mod_env.all_statements);
        for (statements_slice) |stmt_idx| {
            const stmt = mod_env.store.getSourceStatement(stmt_idx);
            const maybe_anno = typeDeclAnno(stmt);
            if (maybe_anno) |anno_idx| {
                if (findTagInTypeAnno(&mod_env.store, &mod_env.common, anno_idx, tag_name)) |r| {
                    return r;
                }
            }
        }
        return null;
    }

    /// Helper function to find a tag declaration (e.g., `WaitingForInit` in `LoopState : [WaitingForInit, ...]`)
    fn findTagDefinition(
        self: *SyntaxChecker,
        build_env: *BuildEnv,
        module_env: *ModuleEnv,
        doc_path: []const u8,
        tag_ref: cir_queries.TagRef,
        current_uri: []const u8,
        oom: *?Allocator.Error,
    ) ?DefinitionResult {
        const tag_name = tag_ref.name;

        // 1. If the tag reference carries an explicit external nominal import identity,
        // navigate directly to that imported module and declaration.
        if (tag_ref.nominal_external) |nom_ext| {
            const found_mod_state: ?*compile.coordinator.ModuleState = switch (nom_ext.module) {
                .import => |import_idx| blk: {
                    const import_idx_int = @backingInt(import_idx);
                    if (import_idx_int >= module_env.imports.imports.len()) break :blk null;
                    const string_idx = module_env.imports.imports.items()[import_idx_int];
                    const module_name = module_env.common.getString(string_idx);
                    const importing_pkg = build_env.findPackageForModulePath(doc_path);
                    break :blk if (std.mem.find(u8, module_name, ".") != null)
                        build_env.findModuleByQualifiedNameInPackage(importing_pkg, module_name)
                    else
                        build_env.findModuleByNameInPackage(importing_pkg, module_name);
                },
                .identity => |identity| findModuleByContentIdentity(build_env, module_env.moduleIdentityHash(identity)),
            };
            if (found_mod_state) |mod_state| {
                if (mod_state.moduleEnv()) |target_mod_env| {
                    const target_node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(nom_ext.target_node_idx));
                    const node_tag = target_mod_env.store.nodes.get(target_node_idx).tag;
                    if (node_tag == .statement_nominal_decl or node_tag == .statement_alias_decl) {
                        const stmt = target_mod_env.store.getSourceStatement(@fromBackingInt(@backingInt(target_node_idx)));
                        const maybe_anno = typeDeclAnno(stmt);
                        if (maybe_anno) |anno_idx| {
                            if (findTagInTypeAnno(&target_mod_env.store, &target_mod_env.common, anno_idx, tag_name)) |tag_region| {
                                const range = cir_queries.regionToRange(target_mod_env, tag_region) orelse return null;
                                const module_uri = noteOom(oom, self.uriForPath(mod_state.path)) orelse return null;
                                return DefinitionResult{
                                    .uri = module_uri,
                                    .range = range,
                                };
                            }
                        }
                    }
                    if (findTagInModuleEnv(target_mod_env, tag_name)) |tag_region| {
                        const range = cir_queries.regionToRange(target_mod_env, tag_region) orelse return null;
                        const module_uri = noteOom(oom, self.uriForPath(mod_state.path)) orelse return null;
                        return DefinitionResult{
                            .uri = module_uri,
                            .range = range,
                        };
                    }
                }
            }
            return null;
        }

        // 2. If the tag reference carries an explicit local nominal declaration identity,
        // navigate directly to that local statement.
        if (tag_ref.nominal_decl) |stmt_idx| {
            const stmt = module_env.store.getSourceStatement(stmt_idx);
            const maybe_anno = typeDeclAnno(stmt);
            if (maybe_anno) |anno_idx| {
                if (findTagInTypeAnno(&module_env.store, &module_env.common, anno_idx, tag_name)) |tag_region| {
                    const range = cir_queries.regionToRange(module_env, tag_region) orelse return null;
                    const uri_copy = noteOom(oom, self.allocator.dupe(u8, current_uri)) orelse return null;
                    return DefinitionResult{
                        .uri = uri_copy,
                        .range = range,
                    };
                }
            }
        }

        // 3. If type inference resolved the tag's type (or the matched condition's type for a pattern tag)
        // to a nominal type or alias, use the exact declaring module identity and source declaration locator.
        const origin_info_opt = resolveTagOrigin(module_env, tag_ref.type_var) orelse (if (tag_ref.match_cond_type_var) |cond_var| resolveTagOrigin(module_env, cond_var) else null);
        if (origin_info_opt) |origin_info| {
            if (origin_info.origin_module == module_env.selfModuleIdentity()) {
                // Defined in current module
                if (origin_info.source_decl.toOptional()) |stmt_num| {
                    const stmt = module_env.store.getSourceStatement(@fromBackingInt(stmt_num));
                    const maybe_anno = typeDeclAnno(stmt);
                    if (maybe_anno) |anno_idx| {
                        if (findTagInTypeAnno(&module_env.store, &module_env.common, anno_idx, tag_name)) |tag_region| {
                            const range = cir_queries.regionToRange(module_env, tag_region) orelse return null;
                            const uri_copy = noteOom(oom, self.allocator.dupe(u8, current_uri)) orelse return null;
                            return DefinitionResult{
                                .uri = uri_copy,
                                .range = range,
                            };
                        }
                    }
                }
                if (findTagInModuleEnv(module_env, tag_name)) |tag_region| {
                    const range = cir_queries.regionToRange(module_env, tag_region) orelse return null;
                    const uri_copy = noteOom(oom, self.allocator.dupe(u8, current_uri)) orelse return null;
                    return DefinitionResult{
                        .uri = uri_copy,
                        .range = range,
                    };
                }
            } else {
                // Defined in a specific external module
                const origin_hash = module_env.moduleIdentityHash(origin_info.origin_module);
                if (findModuleByContentIdentity(build_env, origin_hash)) |target_mod_state| {
                    if (target_mod_state.moduleEnv()) |target_mod_env| {
                        if (origin_info.source_decl.toOptional()) |stmt_num| {
                            const stmt = target_mod_env.store.getSourceStatement(@fromBackingInt(stmt_num));
                            const maybe_anno = typeDeclAnno(stmt);
                            if (maybe_anno) |anno_idx| {
                                if (findTagInTypeAnno(&target_mod_env.store, &target_mod_env.common, anno_idx, tag_name)) |tag_region| {
                                    const range = cir_queries.regionToRange(target_mod_env, tag_region) orelse return null;
                                    const module_uri = noteOom(oom, self.uriForPath(target_mod_state.path)) orelse return null;
                                    return DefinitionResult{
                                        .uri = module_uri,
                                        .range = range,
                                    };
                                }
                            }
                        }
                        if (findTagInModuleEnv(target_mod_env, tag_name)) |tag_region| {
                            const range = cir_queries.regionToRange(target_mod_env, tag_region) orelse return null;
                            const module_uri = noteOom(oom, self.uriForPath(target_mod_state.path)) orelse return null;
                            return DefinitionResult{
                                .uri = module_uri,
                                .range = range,
                            };
                        }
                    }
                }
            }
            return null;
        }

        // 4. If tag has no nominal/alias type origin (e.g. pure open tag), check current module
        if (findTagInModuleEnv(module_env, tag_name)) |tag_region| {
            const range = cir_queries.regionToRange(module_env, tag_region) orelse return null;
            const uri_copy = noteOom(oom, self.allocator.dupe(u8, current_uri)) orelse return null;
            return DefinitionResult{
                .uri = uri_copy,
                .range = range,
            };
        }

        return null;
    }

    /// The URI of the cached copy of the embedded Builtin source, written on
    /// first use so editors can open it.
    fn builtinSourceUri(self: *SyntaxChecker, oom: *?Allocator.Error) ?[]u8 {
        const cache_dir = self.cache_config.getModuleCacheDir(self.allocator) catch |err| switch (err) {
            error.OutOfMemory => {
                oom.* = error.OutOfMemory;
                return null;
            },
            error.NoHomeDirectory => return null,
        };
        const builtin_cache_path = std.fs.path.join(self.allocator, &.{ cache_dir, "Builtin.roc" }) catch |err| {
            self.allocator.free(cache_dir);
            oom.* = err;
            return null;
        };
        self.allocator.free(cache_dir);

        // Write file if it doesn't exist
        if (std.Io.Dir.cwd().access(self.std_io, builtin_cache_path, .{})) |_| {
            // Already exists
        } else |_| {
            // Create parent dirs and write embedded source
            if (std.fs.path.dirname(builtin_cache_path)) |dir| {
                std.Io.Dir.cwd().createDirPath(self.std_io, dir) catch {};
            }
            const file = std.Io.Dir.cwd().createFile(self.std_io, builtin_cache_path, .{}) catch {
                self.allocator.free(builtin_cache_path);
                return null;
            };
            defer file.close(self.std_io);
            file.writeStreamingAll(self.std_io, compiled_builtins.builtin_source) catch {
                self.allocator.free(builtin_cache_path);
                return null;
            };
        }

        const module_uri = self.uriForPath(builtin_cache_path) catch |err| {
            self.allocator.free(builtin_cache_path);
            oom.* = err;
            return null;
        };
        self.allocator.free(builtin_cache_path);

        return module_uri;
    }

    // findLookupAtOffset moved to cir_queries module

    /// The declaration a type annotation's base names.
    fn resolveTypeBase(
        self: *SyntaxChecker,
        build_env: *BuildEnv,
        module_env: *ModuleEnv,
        doc_path: []const u8,
        current_uri: []const u8,
        base_info: CIR.TypeAnno.LocalOrExternal,
        oom: *?Allocator.Error,
    ) ?DefinitionResult {
        const Target = struct { env: *ModuleEnv, decl: CIR.Statement.Idx };
        const target: Target = switch (base_info) {
            .local => |local| .{ .env = module_env, .decl = local.decl_idx },
            .external => |ext| .{
                .env = importedEnvForImport(build_env, module_env, doc_path, ext.module_idx) orelse return null,
                .decl = @fromBackingInt(ext.target_node_idx),
            },
            .external_identity => |ext| .{
                .env = moduleEnvForIdentity(build_env, module_env, ext.module_identity) orelse return null,
                .decl = @fromBackingInt(ext.target_node_idx),
            },
            .builtin => |builtin_type| .{ .env = build_env.builtin_modules.builtin_module.env, .decl = builtinTypeDeclaration(builtin_type) },
            .pending => base.invariant("compiler invariant violated: deferred import reference reached a stage that runs after import resolution", .{}),
        };
        return self.declarationLocation(build_env, module_env, current_uri, target.env, target.env.store.getStatementRegion(target.decl), oom);
    }

    /// The Builtin module's declaration of a builtin type annotation base.
    fn builtinTypeDeclaration(builtin_type: CIR.TypeAnno.Builtin) CIR.Statement.Idx {
        const builtin_indices = compiled_builtins.builtinIndices(CIR);
        inline for (CIR.builtin_type_specs) |spec| {
            const tag_name = spec.type_field[0 .. spec.type_field.len - "_type".len];
            if (@hasField(CIR.TypeAnno.Builtin, tag_name) and builtin_type == @field(CIR.TypeAnno.Builtin, tag_name)) {
                return @field(builtin_indices, spec.type_field);
            }
        }
        base.invariant("compiler invariant violated: builtin type annotation {s} has no Builtin declaration", .{@tagName(builtin_type)});
    }

    /// Find the type annotation at the given offset and return a DefinitionResult.
    /// This recursively walks type annotation trees to find the most specific type at the cursor.
    fn findTypeAnnoAtOffset(
        self: *SyntaxChecker,
        build_env: *BuildEnv,
        module_env: *ModuleEnv,
        doc_path: []const u8,
        current_uri: []const u8,
        type_anno_idx: CIR.TypeAnno.Idx,
        target_offset: u32,
        oom: *?Allocator.Error,
    ) ?DefinitionResult {
        const region = module_env.store.getTypeAnnoRegion(type_anno_idx);
        if (!cir_queries.regionContainsOffset(region, target_offset)) return null;

        switch (module_env.store.typeAnnoKind(type_anno_idx)) {
            .lookup => {
                const lookup = module_env.store.typeAnnoView(type_anno_idx).lookup.decode();
                const type_name = module_env.common.idents.getText(lookup.name);
                self.logDebug(.build, "[DEF] TypeAnno.lookup: type='{s}', base={s}", .{
                    type_name,
                    @tagName(lookup.base),
                });
                return self.resolveTypeBase(build_env, module_env, doc_path, current_uri, lookup.base, oom);
            },
            .apply => {
                const apply = module_env.store.typeAnnoView(type_anno_idx).apply.decode();
                // Type with args like `List(Str)` - check args first, then the base type
                const args_slice = module_env.store.sliceTypeAnnos(apply.args);
                for (args_slice) |arg_idx| {
                    if (self.findTypeAnnoAtOffset(build_env, module_env, doc_path, current_uri, arg_idx, target_offset, oom)) |result| {
                        return result;
                    }
                }
                // If not in args, return the base type
                const type_name = module_env.common.idents.getText(apply.name);
                self.logDebug(.build, "[DEF] TypeAnno.apply: type='{s}', base={s}", .{
                    type_name,
                    @tagName(apply.base),
                });
                return self.resolveTypeBase(build_env, module_env, doc_path, current_uri, apply.base, oom);
            },
            .record => {
                const rec = module_env.store.typeAnnoView(type_anno_idx).record.decode();
                // Check record field types
                const fields_slice = module_env.store.sliceAnnoRecordFields(rec.fields);
                for (fields_slice) |field_idx| {
                    const field = module_env.store.getAnnoRecordField(field_idx);
                    if (self.findTypeAnnoAtOffset(build_env, module_env, doc_path, current_uri, field.ty, target_offset, oom)) |result| {
                        return result;
                    }
                }
                return null;
            },
            .tag_union => {
                const tu = module_env.store.typeAnnoView(type_anno_idx).tag_union.decode();
                // Check tag types
                const tags_slice = module_env.store.sliceTypeAnnos(tu.tags);
                for (tags_slice) |tag_idx| {
                    if (self.findTypeAnnoAtOffset(build_env, module_env, doc_path, current_uri, tag_idx, target_offset, oom)) |result| {
                        return result;
                    }
                }
                if (tu.ext) |ext_idx| {
                    if (self.findTypeAnnoAtOffset(build_env, module_env, doc_path, current_uri, ext_idx, target_offset, oom)) |result| {
                        return result;
                    }
                }
                return null;
            },
            .tag => {
                const t = module_env.store.typeAnnoView(type_anno_idx).tag.decode();
                // Check tag argument types
                const args_slice = module_env.store.sliceTypeAnnos(t.args);
                for (args_slice) |arg_idx| {
                    if (self.findTypeAnnoAtOffset(build_env, module_env, doc_path, current_uri, arg_idx, target_offset, oom)) |result| {
                        return result;
                    }
                }
                return null;
            },
            .@"fn" => {
                const f = module_env.store.typeAnnoView(type_anno_idx).@"fn".decode();
                // Check function argument and return types
                const args_slice = module_env.store.sliceTypeAnnos(f.args);
                for (args_slice) |arg_idx| {
                    if (self.findTypeAnnoAtOffset(build_env, module_env, doc_path, current_uri, arg_idx, target_offset, oom)) |result| {
                        return result;
                    }
                }
                if (self.findTypeAnnoAtOffset(build_env, module_env, doc_path, current_uri, f.ret, target_offset, oom)) |result| {
                    return result;
                }
                return null;
            },
            .tuple => {
                const t = module_env.store.typeAnnoView(type_anno_idx).tuple.decode();
                // Check tuple element types
                const elems_slice = module_env.store.sliceTypeAnnos(t.elems);
                for (elems_slice) |elem_idx| {
                    if (self.findTypeAnnoAtOffset(build_env, module_env, doc_path, current_uri, elem_idx, target_offset, oom)) |result| {
                        return result;
                    }
                }
                return null;
            },
            .parens => {
                const p = module_env.store.typeAnnoView(type_anno_idx).parens.decode();
                // Unwrap and recurse
                return self.findTypeAnnoAtOffset(build_env, module_env, doc_path, current_uri, p.anno, target_offset, oom);
            },
            .rigid_var, .rigid_var_lookup, .underscore, .malformed => {
                // These don't have type definitions to navigate to
                return null;
            },
        }
    }

    /// Search the type annotations of statements nested in blocks reachable
    /// through lambdas, closures, `if`, `match`, and calls.
    fn findTypeAnnoInExpr(
        self: *SyntaxChecker,
        build_env: *BuildEnv,
        module_env: *ModuleEnv,
        doc_path: []const u8,
        expr_idx: CIR.Expr.Idx,
        target_offset: u32,
        current_uri: []const u8,
        oom: *?Allocator.Error,
    ) ?DefinitionResult {
        const Search = struct {
            checker: *SyntaxChecker,
            build_env: *BuildEnv,
            module_env: *ModuleEnv,
            doc_path: []const u8,
            target_offset: u32,
            current_uri: []const u8,
            oom: *?Allocator.Error,
            result: ?DefinitionResult = null,

            fn visitExpr(_: *@This(), _: CIR.Expr.Idx, expr: CIR.Expr) VisitAction {
                return switch (expr) {
                    .e_block, .e_lambda, .e_closure, .e_if, .e_match, .e_call => .continue_traversal,
                    .e_num,
                    .e_frac_f32,
                    .e_frac_f64,
                    .e_dec,
                    .e_dec_small,
                    .e_num_from_numeral,
                    .e_typed_int,
                    .e_typed_frac,
                    .e_typed_num_from_numeral,
                    .e_str_segment,
                    .e_str,
                    .e_bytes_literal,
                    .e_lookup_local,
                    .e_lookup_external,
                    .e_lookup_associated_local,
                    .e_lookup_associated,
                    .e_lookup_associated_resolved,
                    .e_lookup_required,
                    .e_list,
                    .e_empty_list,
                    .e_tuple,
                    .e_record,
                    .e_empty_record,
                    .e_tag,
                    .e_nominal,
                    .e_nominal_external,
                    .e_zero_argument_tag,
                    .e_hosted_lambda,
                    .e_binop,
                    .e_unary_minus,
                    .e_field_access,
                    .e_method_call,
                    .e_dispatch_call,
                    .e_interpolation,
                    .e_structural_eq,
                    .e_structural_hash,
                    .e_method_eq,
                    .e_type_method_call,
                    .e_type_dispatch_call,
                    .e_tuple_access,
                    .e_runtime_error,
                    .e_crash,
                    .e_dbg,
                    .e_expect_err,
                    .e_expect,
                    .e_ellipsis,
                    .e_anno_only,
                    .e_derived_method,
                    .e_return,
                    .e_break,
                    .e_for,
                    .e_run_low_level,
                    => .skip_children,
                    .e_deferred_import_ref => base.invariant("compiler invariant violated: deferred import reference reached a stage that runs after import resolution", .{}),
                };
            }

            fn visitStmt(search: *@This(), _: CIR.Statement.Idx, stmt: CIR.Statement) VisitAction {
                const type_anno_idx = statementTypeAnno(search.module_env, stmt) orelse return .continue_traversal;
                const found = search.checker.findTypeAnnoAtOffset(search.build_env, search.module_env, search.doc_path, search.current_uri, type_anno_idx, search.target_offset, search.oom) orelse return .continue_traversal;
                search.result = found;
                return .stop;
            }
        };

        var search = Search{
            .checker = self,
            .build_env = build_env,
            .module_env = module_env,
            .doc_path = doc_path,
            .target_offset = target_offset,
            .current_uri = current_uri,
            .oom = oom,
        };
        var visitor = CirVisitor(Search).init(&search, .{
            .visit_expr_pre = Search.visitExpr,
            .visit_stmt_pre = Search.visitStmt,
        });
        visitor.walkExpr(&module_env.store, expr_idx);
        return search.result;
    }

    /// Result of finding highlights for a symbol
    pub const HighlightResult = struct {
        regions: []LspRange,

        pub fn deinit(self: HighlightResult, allocator: std.mem.Allocator) void {
            allocator.free(self.regions);
        }
    };

    /// Get all occurrences of the symbol at the given position.
    /// Uses CIR to properly handle scoped variables (shadowing).
    pub fn getHighlightsAtPosition(
        self: *SyntaxChecker,
        uri: []const u8,
        override_text: ?[]const u8,
        line: u32,
        character: u32,
    ) QueryError!?HighlightResult {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        var build = try self.prepareDocumentBuild(uri, override_text);
        defer build.deinit();

        self.logDebug(.build, "highlights: document {s} reused={}", .{ build.absolute_path, build.reused });

        if (!build.build_succeeded) {
            self.logDebug(.build, "highlights: build unavailable for {s}", .{build.absolute_path});
            return null;
        }

        // Get module environment
        const module_env = build.getModuleEnv() orelse return null;

        // Convert LSP position to byte offset
        const target_offset = pos.positionToOffset(module_env, line, character) orelse return null;

        const symbols = try build.handle.sourceSymbols(module_env, resolveSourceMethod);
        if (symbols.at(target_offset)) |occurrence| {
            return HighlightResult{ .regions = try symbols.ranges(occurrence.pattern, true) };
        }

        // Resolve the symbol at this position. The cursor may sit on the
        // definition or on any reference to it; both resolve to the pattern
        // that owns the binding.
        const target_pattern = cir_queries.resolveSymbolAtOffset(module_env, target_offset) orelse return null;

        return HighlightResult{
            .regions = try self.collectSymbolRegions(module_env, target_pattern),
        };
    }

    /// Collect every source range that names `target_pattern`: the binding
    /// itself, the name on its type annotation if it has one, and every
    /// reference to it.
    ///
    /// This is the set a rename must rewrite, so highlighting and renaming
    /// share it rather than each deciding what counts as an occurrence.
    /// Caller owns the returned slice.
    fn collectSymbolRegions(
        self: *SyntaxChecker,
        module_env: *ModuleEnv,
        target_pattern: CIR.Pattern.Idx,
    ) Allocator.Error![]LspRange {
        var regions = try cir_queries.collectDeclarationRegions(module_env, target_pattern, self.allocator);
        errdefer regions.deinit(self.allocator);

        var lookup_regions = try cir_queries.collectReferences(module_env, target_pattern, self.allocator);
        defer lookup_regions.deinit(self.allocator);
        try regions.appendSlice(self.allocator, lookup_regions.items);

        return regions.toOwnedSlice(self.allocator);
    }

    /// One inferred type, ready to be shown against the name it belongs to.
    pub const InlayHint = struct {
        line: u32,
        character: u32,
        /// The rendered type, including its leading `: `. Owned by the result.
        label: []u8,
        /// The edit that writes this type into the source, for a client that
        /// lets the reader accept a hint. Null where no annotation can be
        /// written: Roc has no inline `name : Type = value` form, so accepting
        /// a hint has to insert a line above the binding, and not every
        /// binding a hint is drawn on can take one.
        edit: ?AnnotationEdit,
    };

    /// The hints for one requested range.
    pub const InlayHintsResult = struct {
        hints: []InlayHint,

        pub fn deinit(self: InlayHintsResult, allocator: std.mem.Allocator) void {
            for (self.hints) |hint| {
                allocator.free(hint.label);
                if (hint.edit) |edit| allocator.free(edit.new_text);
            }
            allocator.free(self.hints);
        }
    };

    /// The line break generated source is written with.
    ///
    /// It comes from the document the client holds, not from the module: the
    /// compiler rewrites CRLF to LF as it loads a file, so by the time there
    /// are types to read there is no `\r` left to find. Writing a lone `\n`
    /// into a CRLF document would leave mixed endings behind for a formatter,
    /// a diff, or an EOL-strict editor to report.
    ///
    /// A document nobody has open has no text to read, and LF is the answer
    /// the normalized source would give anyway.
    fn documentLineEnding(module_env: *ModuleEnv, override_text: ?[]const u8) []const u8 {
        return pos.lineEnding(override_text orelse module_env.common.source);
    }

    /// An insertion that writes a binding's inferred type above it.
    pub const AnnotationEdit = struct {
        /// Where the text goes. This inserts, so the range is empty.
        range: LspRange,
        /// The line to insert, newline included. Owned by whoever holds it.
        new_text: []u8,
    };

    /// Build the edit that writes `rendered` as `binding`'s annotation, or
    /// null when the binding cannot take one.
    ///
    /// The annotation is a line of its own above the binding, so the binding
    /// has to open its line. Anything else in front of it - a block written on
    /// a single line, for one - would be split across the inserted line break.
    ///
    /// The caller has already established that `binding` is what its line
    /// declares; a lambda parameter is not, and its line belongs to the
    /// parameter list.
    fn annotationInsertion(
        self: *SyntaxChecker,
        module_env: *ModuleEnv,
        binding: cir_queries.UnannotatedBinding,
        rendered: []const u8,
        eol: []const u8,
    ) Allocator.Error!?AnnotationEdit {
        const line_starts = module_env.getLineStartsAll();
        if (binding.range.start_line >= line_starts.len) return null;
        const line_start = line_starts[binding.range.start_line];
        if (line_start > binding.region.start.offset) return null;

        const indent = module_env.common.source[line_start..binding.region.start.offset];
        for (indent) |byte| {
            if (byte != ' ' and byte != '\t') return null;
        }

        // The collected binding is spelled exactly its name, so the source
        // under it is the name to write the annotation for.
        const name = module_env.common.source[binding.region.start.offset..binding.region.end.offset];

        return AnnotationEdit{
            .range = .{
                .start_line = binding.range.start_line,
                .start_col = 0,
                .end_line = binding.range.start_line,
                .end_col = 0,
            },
            .new_text = try std.fmt.allocPrint(self.allocator, "{s}{s} : {s}{s}", .{ indent, name, rendered, eol }),
        };
    }

    /// Render the inferred type of every unannotated binding in a line range.
    ///
    /// Roc infers most types, and an annotation may leave parts of one to
    /// inference with `_`, so the type a binding actually has is often written
    /// nowhere in the file. These hints put it next to the name.
    ///
    /// Bindings that carry a written annotation are skipped: their type is
    /// already on screen, and repeating it would only add noise.
    pub fn getInlayHints(
        self: *SyntaxChecker,
        uri: []const u8,
        override_text: ?[]const u8,
        start_line: u32,
        end_line: u32,
    ) QueryError!?InlayHintsResult {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        var build = try self.prepareDocumentBuild(uri, override_text);
        defer build.deinit();

        self.logDebug(.build, "inlayHint: document {s} reused={}", .{ build.absolute_path, build.reused });

        if (!build.build_succeeded) {
            self.logDebug(.build, "inlayHint: build unavailable for {s}", .{build.absolute_path});
            return null;
        }

        const module_env = build.getModuleEnv() orelse return null;

        // The request names whole lines; widen to the byte span they cover.
        const start_offset = pos.positionToOffset(module_env, start_line, 0) orelse return null;
        const line_starts = module_env.getLineStartsAll();

        // `end_line` is whatever the client sent, so widen before adding one:
        // a u32 maximum would otherwise overflow ahead of the bounds check.
        // The widening target is `u64` rather than `usize`, which is itself 32
        // bits on a 32-bit build and would overflow on the same input.
        const line_after_end: u64 = @as(u64, end_line) + 1;
        const end_offset: u32 = if (line_after_end < @as(u64, line_starts.len))
            line_starts[@intCast(line_after_end)]
        else
            @intCast(module_env.common.source.len);

        var bindings = try cir_queries.collectUnannotatedBindings(module_env, start_offset, end_offset, self.allocator);
        defer bindings.deinit(self.allocator);

        const eol = documentLineEnding(module_env, override_text);

        var hints: std.ArrayList(InlayHint) = .empty;
        errdefer {
            for (hints.items) |hint| {
                self.allocator.free(hint.label);
                if (hint.edit) |edit| self.allocator.free(edit.new_text);
            }
            hints.deinit(self.allocator);
        }

        var type_writer = try module_env.initTypeWriter();
        defer type_writer.deinit();

        for (bindings.items) |binding| {
            type_writer.reset();
            type_writer.write(ModuleEnv.varFrom(binding.pattern), .one_line) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                else => continue,
            };

            const rendered = type_writer.get();
            if (rendered.len == 0) continue;

            // The label is cut to keep the line readable; the edit writes the
            // type in full, because a cut one would not compile. Only a
            // binding a definition or a statement declares can carry the edit:
            // an annotation written above anything else lands where it does
            // not belong, in a lambda's parameter list most of all.
            const edit = if (binding.is_declaration)
                try self.annotationInsertion(module_env, binding, rendered, eol)
            else
                null;
            errdefer if (edit) |unused| self.allocator.free(unused.new_text);

            const shown = truncateTypeLabel(rendered);
            const label = if (shown.len < rendered.len)
                try std.fmt.allocPrint(self.allocator, ": {s}…", .{shown})
            else
                try std.fmt.allocPrint(self.allocator, ": {s}", .{shown});
            errdefer self.allocator.free(label);

            try hints.append(self.allocator, .{
                .line = binding.range.end_line,
                .character = binding.range.end_col,
                .label = label,
                .edit = edit,
            });
        }

        return InlayHintsResult{
            .hints = try hints.toOwnedSlice(self.allocator),
        };
    }

    /// One edit the editor may offer, ready to be sent as a `CodeAction`.
    pub const CodeAction = struct {
        /// What the editor shows in its menu. Owned by the result.
        title: []u8,
        /// The LSP `CodeActionKind` this belongs under.
        kind: []const u8,
        /// Where the text goes. Both actions insert, so this range is empty.
        range: LspRange,
        /// The source to insert there. Owned by the result.
        new_text: []u8,
    };

    /// The actions offered for one requested range.
    pub const CodeActionsResult = struct {
        actions: []CodeAction,

        pub fn deinit(self: CodeActionsResult, allocator: std.mem.Allocator) void {
            for (self.actions) |action| {
                allocator.free(action.title);
                allocator.free(action.new_text);
            }
            allocator.free(self.actions);
        }
    };

    /// The `CodeActionKind` both offered actions belong to.
    const refactor_rewrite_kind = "refactor.rewrite";

    /// Offer the edits that apply to a requested range.
    ///
    /// Two are offered today, both written from the checked types: an
    /// annotation for a binding that infers its type, and an `expect` that
    /// calls a top-level function. Both need types, so a document that does
    /// not build offers nothing.
    pub fn getCodeActions(
        self: *SyntaxChecker,
        uri: []const u8,
        override_text: ?[]const u8,
        start_line: u32,
        start_character: u32,
        end_line: u32,
        end_character: u32,
    ) QueryError!?CodeActionsResult {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        var build = try self.prepareDocumentBuild(uri, override_text);
        defer build.deinit();

        self.logDebug(.build, "codeAction: document {s} reused={}", .{ build.absolute_path, build.reused });

        if (!build.build_succeeded) {
            self.logDebug(.build, "codeAction: build unavailable for {s}", .{build.absolute_path});
            return null;
        }

        const module_env = build.getModuleEnv() orelse return null;

        // A selection reaching the last line ends one line past the document,
        // and some clients spell "the whole line" with a character far past
        // its length. Either would reject the request outright, answering that
        // nothing may be done here for a range that covers a whole function.
        const start_offset = pos.positionToOffsetClamped(module_env, start_line, start_character);
        const end_offset = pos.positionToOffsetClamped(module_env, end_line, end_character);
        if (end_offset < start_offset) return null;

        var actions: std.ArrayList(CodeAction) = .empty;
        errdefer {
            for (actions.items) |action| {
                self.allocator.free(action.title);
                self.allocator.free(action.new_text);
            }
            actions.deinit(self.allocator);
        }

        const eol = documentLineEnding(module_env, override_text);
        try self.appendAnnotationActions(module_env, start_offset, end_offset, eol, &actions);
        try self.appendExpectTestActions(module_env, start_offset, end_offset, eol, &actions);

        return CodeActionsResult{
            .actions = try actions.toOwnedSlice(self.allocator),
        };
    }

    /// Add one action per binding in the range that can take an annotation,
    /// in source order.
    ///
    /// A range covering several bindings has no one right answer, and the
    /// protocol does not ask for one: `textDocument/codeAction` answers with a
    /// menu. Every title names its binding, so the reader picks the intended
    /// one instead of a rule guessing at it. Earlier rules did guess -- first
    /// by the shortest name, then by the last position -- and each picked the
    /// wrong binding for some arrangement of the same selection.
    ///
    /// A cursor, which is how the request usually arrives, touches one name and
    /// so still produces one action.
    fn appendAnnotationActions(
        self: *SyntaxChecker,
        module_env: *ModuleEnv,
        start_offset: u32,
        end_offset: u32,
        eol: []const u8,
        actions: *std.ArrayList(CodeAction),
    ) Allocator.Error!void {
        var bindings = try cir_queries.collectUnannotatedBindings(module_env, start_offset, end_offset, self.allocator);
        defer bindings.deinit(self.allocator);
        if (bindings.items.len == 0) return;

        // The walk finds bindings in traversal order; the menu reads better in
        // the order the file writes them.
        std.mem.sort(cir_queries.UnannotatedBinding, bindings.items, {}, bindingPrecedes);

        var type_writer = try module_env.initTypeWriter();
        defer type_writer.deinit();

        for (bindings.items) |target| {
            // A lambda parameter and a destructured field are bindings too,
            // and an annotation belongs to neither: it is a line of its own
            // above what that line declares.
            if (!target.is_declaration) continue;

            type_writer.reset();
            type_writer.write(ModuleEnv.varFrom(target.pattern), .one_line) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                else => continue,
            };

            const rendered = type_writer.get();
            if (rendered.len == 0) continue;

            const edit = try self.annotationInsertion(module_env, target, rendered, eol) orelse continue;
            errdefer self.allocator.free(edit.new_text);

            const name = module_env.common.source[target.region.start.offset..target.region.end.offset];
            const title = try std.fmt.allocPrint(self.allocator, "Annotate '{s}' with its inferred type", .{name});
            errdefer self.allocator.free(title);

            try actions.append(self.allocator, .{
                .title = title,
                .kind = refactor_rewrite_kind,
                .range = edit.range,
                .new_text = edit.new_text,
            });
        }
    }

    /// Order two bindings by where their names are written.
    fn bindingPrecedes(_: void, left: cir_queries.UnannotatedBinding, right: cir_queries.UnannotatedBinding) bool {
        return left.region.start.offset < right.region.start.offset;
    }

    /// Add one action per top-level function in the range that a test can be
    /// written for, in source order.
    ///
    /// A range covering several functions has no one right answer, for the
    /// same reason an annotation over several bindings does not: nothing about
    /// the range says which function was meant. Every function the range
    /// reaches is offered, named, and the reader picks.
    ///
    /// A cursor, which is how the request usually arrives, touches one
    /// function and so still produces at most one action.
    fn appendExpectTestActions(
        self: *SyntaxChecker,
        module_env: *ModuleEnv,
        start_offset: u32,
        end_offset: u32,
        eol: []const u8,
        actions: *std.ArrayList(CodeAction),
    ) Allocator.Error!void {
        var definitions = try cir_queries.collectTopLevelDefinitionsInRange(module_env, start_offset, end_offset, self.allocator);
        defer definitions.deinit(self.allocator);

        for (definitions.items) |definition| {
            const new_text = try code_action.renderExpectTest(
                self.allocator,
                module_env,
                definition.name,
                ModuleEnv.varFrom(definition.pattern),
                eol,
            ) orelse continue;
            errdefer self.allocator.free(new_text);

            const title = try std.fmt.allocPrint(self.allocator, "Generate an expect test for '{s}'", .{definition.name});
            errdefer self.allocator.free(title);

            try actions.append(self.allocator, .{
                .title = title,
                .kind = refactor_rewrite_kind,
                .range = .{
                    .start_line = definition.end.line,
                    .start_col = definition.end.character,
                    .end_line = definition.end.line,
                    .end_col = definition.end.character,
                },
                .new_text = new_text,
            });
        }
    }

    /// Every place a symbol is written, split the way LSP asks for it.
    pub const ReferencesResult = struct {
        regions: []LspRange,

        pub fn deinit(self: ReferencesResult, allocator: std.mem.Allocator) void {
            allocator.free(self.regions);
        }
    };

    /// Find every occurrence of the symbol at the given position.
    ///
    /// Unlike rename, this reports rather than rewrites, so it is not limited
    /// to plain `assign` bindings: any pattern the cursor resolves to can have
    /// its uses listed.
    ///
    /// When `include_declaration` is false the binding site and its annotation
    /// name are left out, keeping the places the symbol is read or reassigned.
    pub fn getReferencesAtPosition(
        self: *SyntaxChecker,
        uri: []const u8,
        override_text: ?[]const u8,
        line: u32,
        character: u32,
        include_declaration: bool,
    ) QueryError!?ReferencesResult {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        var build = try self.prepareDocumentBuild(uri, override_text);
        defer build.deinit();

        self.logDebug(.build, "references: document {s} reused={}", .{ build.absolute_path, build.reused });

        if (!build.build_succeeded) {
            self.logDebug(.build, "references: build unavailable for {s}", .{build.absolute_path});
            return null;
        }

        const module_env = build.getModuleEnv() orelse return null;
        const target_offset = pos.positionToOffset(module_env, line, character) orelse return null;
        const symbols = try build.handle.sourceSymbols(module_env, resolveSourceMethod);
        if (symbols.at(target_offset)) |occurrence| {
            return ReferencesResult{ .regions = try symbols.ranges(occurrence.pattern, include_declaration) };
        }
        const target_pattern = cir_queries.resolveSymbolAtOffset(module_env, target_offset) orelse return null;

        var regions: std.ArrayList(LspRange) = .empty;
        errdefer regions.deinit(self.allocator);

        if (include_declaration) {
            var declarations = try cir_queries.collectDeclarationRegions(module_env, target_pattern, self.allocator);
            defer declarations.deinit(self.allocator);
            try regions.appendSlice(self.allocator, declarations.items);
        }

        var lookups = try cir_queries.collectReferences(module_env, target_pattern, self.allocator);
        defer lookups.deinit(self.allocator);
        try regions.appendSlice(self.allocator, lookups.items);

        return ReferencesResult{
            .regions = try regions.toOwnedSlice(self.allocator),
        };
    }

    /// What checking a new name against the surrounding scopes established.
    const ScopeCheck = enum {
        /// No other binding of that name is live where the renamed one is.
        clear,
        /// Another such binding is live, so the rewrite would capture or shadow.
        taken,
        /// The renamed binding's extent was not found, so nothing was checked.
        scope_unavailable,
    };

    /// Whether renaming `target_pattern` to `new_name` would collide with
    /// another binding of that name.
    ///
    /// Rename rewrites text, but a name means whichever binding is live where
    /// it is written. If a different `new_name` binding is live anywhere the
    /// renamed one is, the rewrite silently repoints a reference: renaming `k`
    /// in `|v| { helper = |k| k + v }` to `v` yields `|v| v + v`, which
    /// compiles and computes something else.
    ///
    /// Two bindings whose live ranges overlap cannot both be called
    /// `new_name`, so an overlap is refused. Bindings in unrelated scopes do
    /// not overlap and stay renameable.
    fn checkNewNameAgainstScope(
        handle: *BuildEnvHandle,
        module_env: *ModuleEnv,
        target_pattern: CIR.Pattern.Idx,
        new_name: []const u8,
    ) Allocator.Error!ScopeCheck {
        const bindings = try handle.scopeBindings(module_env);

        var target_binding: ?scope_map.Binding = null;
        for (bindings) |binding| {
            if (@backingInt(binding.pattern_idx) == @backingInt(target_pattern)) {
                target_binding = binding;
                break;
            }
        }

        // Without the renamed binding's own extent there is nothing to compare
        // against. Refuse, but say which of the two happened:
        // "the name is taken" would be a claim about the code that has not
        // been established.
        const target = target_binding orelse return .scope_unavailable;

        for (bindings) |binding| {
            if (@backingInt(binding.pattern_idx) == @backingInt(target_pattern)) continue;
            if (!std.mem.eql(u8, module_env.common.idents.getText(binding.ident), new_name)) continue;
            if (scope_map.ScopeMap.scopesOverlap(binding, target)) {
                return .taken;
            }
        }
        return .clear;
    }

    /// Why a rename request could not be answered with edits.
    pub const RenameRejection = union(enum) {
        /// The position does not name a binding this server can rename.
        not_a_local_binding,
        /// The requested new name is not usable in place of the old one.
        bad_new_name: rename_rules.Rejection,
        /// Another binding of the requested name is live where the renamed one
        /// is, so the rewrite would capture or shadow it.
        name_already_in_scope,
        /// The renamed binding's extent could not be determined, so the rename
        /// could not be checked for capture at all.
        scope_unavailable,
        /// The binding's own declaration could not be pinned to exactly its
        /// name, so rewriting it would take neighbouring source with it.
        declaration_not_isolated,
        /// Generic or implicit dispatch has no unambiguous editable name.
        ambiguous_method,
        /// The edited document could not preserve the original binding graph.
        changes_resolution,
    };

    /// The edits a rename produces, all within the requested document.
    pub const RenameResult = struct {
        regions: []LspRange,
        /// The name being replaced, owned by this result.
        old_name: []u8,

        pub fn deinit(self: RenameResult, allocator: std.mem.Allocator) void {
            allocator.free(self.regions);
            allocator.free(self.old_name);
        }
    };

    /// A rename request either produces edits or is refused with a reason.
    pub const RenameOutcome = union(enum) {
        edits: RenameResult,
        rejected: RenameRejection,
    };

    /// What the editor needs to open its rename prompt.
    pub const PrepareRenameResult = struct {
        /// The occurrence under the cursor, which the editor highlights.
        range: LspRange,
        /// The current name, pre-filled into the prompt. Owned by this result.
        placeholder: []u8,

        pub fn deinit(self: PrepareRenameResult, allocator: std.mem.Allocator) void {
            allocator.free(self.placeholder);
        }
    };

    /// Report whether the symbol at the given position can be renamed, and
    /// under what name the editor should prompt.
    ///
    /// Returns null when there is nothing renameable there, which the editor
    /// shows by refusing to open its rename prompt at all.
    pub fn prepareRenameAtPosition(
        self: *SyntaxChecker,
        uri: []const u8,
        override_text: ?[]const u8,
        line: u32,
        character: u32,
    ) QueryError!?PrepareRenameResult {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        var build = try self.prepareDocumentBuild(uri, override_text);
        defer build.deinit();

        self.logDebug(.build, "prepareRename: document {s} reused={}", .{ build.absolute_path, build.reused });

        // Rename must never be answered from a partial build: rewriting every
        // occurrence but one silently breaks the program, so refusing is the
        // only honest answer when the CIR is unavailable.
        if (!build.build_succeeded) {
            self.logDebug(.build, "prepareRename: build unavailable for {s}", .{build.absolute_path});
            return null;
        }

        const module_env = build.getModuleEnv() orelse return null;
        const target_offset = pos.positionToOffset(module_env, line, character) orelse return null;
        const symbols = try build.handle.sourceSymbols(module_env, resolveSourceMethod);
        const occurrence = symbols.at(target_offset) orelse return null;
        const binding = symbols.bindings.get(occurrence.pattern) orelse return null;
        if (!symbols.complete(occurrence.pattern)) return null;
        return PrepareRenameResult{
            .range = cir_queries.regionToRange(module_env, occurrence.region) orelse return null,
            .placeholder = try self.allocator.dupe(u8, binding.name),
        };
    }

    /// Produce the edits that rename the symbol at the given position.
    ///
    /// Returns null when the document could not be built; a built document
    /// with nothing renameable at that position is reported as a rejection
    /// instead, so the editor can say why.
    pub fn getRenameEditsAtPosition(
        self: *SyntaxChecker,
        uri: []const u8,
        override_text: ?[]const u8,
        line: u32,
        character: u32,
        new_name: []const u8,
    ) QueryError!?RenameOutcome {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        var build = try self.prepareDocumentBuild(uri, override_text);
        defer build.deinit();

        self.logDebug(.build, "rename: document {s} reused={}", .{ build.absolute_path, build.reused });

        if (!build.build_succeeded) {
            self.logDebug(.build, "rename: build unavailable for {s}", .{build.absolute_path});
            return null;
        }

        const module_env = build.getModuleEnv() orelse return null;
        const target_offset = pos.positionToOffset(module_env, line, character) orelse
            return RenameOutcome{ .rejected = .not_a_local_binding };

        const symbols = try build.handle.sourceSymbols(module_env, resolveSourceMethod);
        const occurrence = symbols.at(target_offset) orelse
            return RenameOutcome{ .rejected = .not_a_local_binding };
        const binding = symbols.bindings.get(occurrence.pattern) orelse
            return RenameOutcome{ .rejected = .declaration_not_isolated };
        if (!symbols.complete(occurrence.pattern)) return RenameOutcome{ .rejected = .ambiguous_method };
        const old_name = binding.name;
        if (try rename_rules.checkNewName(self.allocator, old_name, new_name)) |rejection| {
            return RenameOutcome{ .rejected = .{ .bad_new_name = rejection } };
        }

        if (binding.associated) {
            if (!std.mem.eql(u8, old_name, new_name) and
                !try self.validateAssociatedRename(&build, symbols, occurrence.pattern, uri, new_name))
            {
                return RenameOutcome{ .rejected = .changes_resolution };
            }
        } else {
            switch (try checkNewNameAgainstScope(build.handle, module_env, occurrence.pattern, new_name)) {
                .clear => {},
                .taken => return RenameOutcome{ .rejected = .name_already_in_scope },
                .scope_unavailable => return RenameOutcome{ .rejected = .scope_unavailable },
            }
        }

        const regions = try symbols.ranges(occurrence.pattern, true);
        errdefer self.allocator.free(regions);

        return RenameOutcome{ .edits = .{
            .regions = regions,
            .old_name = try self.allocator.dupe(u8, old_name),
        } };
    }

    /// Checking the edit uses the compiler's real associated-name resolution,
    /// including aliases and forward references. The speculative build is never
    /// installed as the open document or published, and never edits source files.
    fn validateAssociatedRename(
        self: *SyntaxChecker,
        original: *DocumentBuild,
        symbols: *const source_symbols.Index,
        pattern: CIR.Pattern.Idx,
        uri: []const u8,
        new_name: []const u8,
    ) QueryError!bool {
        var edit = try symbols.edit(pattern, new_name);
        defer edit.deinit();
        // createBuildEnv can release the previous build; keep the original
        // explicitly alive even if this query was answered from that snapshot.
        original.handle.retain("rename_validation");
        defer original.handle.release("rename_validation");
        const candidate = try self.createBuildEnv();
        defer candidate.release(owner_build);
        var session = try BuildSession.init(self.allocator, self.std_io, candidate.envPtr(), uri, edit.text.items, self.workspace_root);
        defer session.deinit();
        if (!session.build_succeeded or !documentParsedCleanly(candidate.envPtr(), session.absolute_path)) return false;
        if (!original.has_reports and self.documentHasReports(session.absolute_path, session.drained_reports)) return false;
        const env = session.getModuleEnv() orelse return false;
        const after = try candidate.sourceSymbols(env, resolveSourceMethod);
        const declaration = symbols.bindings.get(pattern) orelse return false;
        const renamed = after.at(edit.mapRegion(declaration.region).start.offset) orelse return false;
        if (!after.complete(renamed.pattern)) return false;
        return symbols.preservesBindings(after, &edit);
    }

    fn resolveSourceMethod(env: *ModuleEnv, receiver: CIR.Expr.Idx, method: base.Ident.Idx) source_symbols.MethodTarget {
        const owner = resolveMethodOwnerForLookup(env, ModuleEnv.varFrom(receiver)) orelse return .unresolved;
        if (owner.builtin_origin or owner.origin_module != env.selfModuleIdentity()) return .external;
        const binding = env.lookupMethodBindingForOwnerConst(owner.owner, method) orelse return .unresolved;
        return .{ .local = env.store.getDef(binding.def_idx).pattern };
    }

    /// Find the pattern_idx at the given offset.
    /// Returns the pattern being defined or referenced at that position.
    pub fn getDocumentSymbols(
        self: *SyntaxChecker,
        allocator: std.mem.Allocator,
        uri: []const u8,
        source: []const u8,
    ) QueryError![]document_symbol_handler.SymbolInformation {
        const SymbolInformation = document_symbol_handler.SymbolInformation;

        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        var build = try self.prepareDocumentBuild(uri, source);
        defer build.deinit();

        self.logDebug(.build, "symbols: document {s} reused={}", .{ build.absolute_path, build.reused });

        if (!build.build_succeeded) {
            self.logDebug(.build, "symbols: build unavailable for {s}", .{build.absolute_path});
            return &[_]SymbolInformation{};
        }

        const module_env = build.getModuleEnv() orelse return &[_]SymbolInformation{};

        // Build line offset table
        const line_offsets = try pos.LineOffsets.init(allocator, source);
        defer line_offsets.deinit();

        var symbols: std.ArrayList(SymbolInformation) = .empty;
        errdefer {
            for (symbols.items) |*sym| {
                allocator.free(sym.name);
            }
            symbols.deinit(allocator);
        }

        // Check top-level definitions (modules/apps store functions here)
        const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
        self.logDebug(.build, "symbols: all_defs.len={}, all_statements.len={}", .{
            defs_slice.len,
            module_env.store.sliceStatements(module_env.all_statements).len,
        });
        for (defs_slice) |def_idx| {
            const def = module_env.store.getDef(def_idx);
            if (extractSymbolFromDecl(module_env, def.pattern, def.expr, source, uri, &line_offsets)) |symbol| {
                self.logDebug(.build, "symbols: found def symbol '{s}'", .{symbol.name});
                try appendOwnedSymbol(allocator, &symbols, symbol);
            }
        }

        // Also check top-level statements (some module types use these)
        const local_statements_slice = module_env.store.sliceStatements(module_env.all_statements);
        for (local_statements_slice) |stmt_idx| {
            const stmt = module_env.store.getSourceStatement(stmt_idx);
            const stmt_tag = std.meta.activeTag(stmt);
            if (stmt_tag == .s_alias_decl) {
                if (extractSymbolFromTypeDecl(module_env, stmt.s_alias_decl.header, stmt_idx, uri, &line_offsets, .class)) |symbol| {
                    self.logDebug(.build, "symbols: found alias symbol '{s}'", .{symbol.name});
                    try appendOwnedSymbol(allocator, &symbols, symbol);
                }
                continue;
            }
            if (stmt_tag == .s_nominal_decl) {
                if (extractSymbolFromTypeDecl(module_env, stmt.s_nominal_decl.header, stmt_idx, uri, &line_offsets, .@"struct")) |symbol| {
                    self.logDebug(.build, "symbols: found nominal symbol '{s}'", .{symbol.name});
                    try appendOwnedSymbol(allocator, &symbols, symbol);
                }
                continue;
            }
            if (stmt_tag == .s_where_alias_decl) {
                if (extractSymbolFromTypeDecl(module_env, stmt.s_where_alias_decl.header, stmt_idx, uri, &line_offsets, .interface)) |symbol| {
                    self.logDebug(.build, "symbols: found where alias symbol '{s}'", .{symbol.name});
                    try appendOwnedSymbol(allocator, &symbols, symbol);
                }
                continue;
            }

            const stmt_parts = module_lookup.getStatementParts(stmt);

            if (stmt_parts.pattern) |pattern_idx| {
                if (stmt_parts.expr) |expr_idx| {
                    if (extractSymbolFromDecl(module_env, pattern_idx, expr_idx, source, uri, &line_offsets)) |symbol| {
                        self.logDebug(.build, "symbols: found stmt symbol '{s}'", .{symbol.name});
                        try appendOwnedSymbol(allocator, &symbols, symbol);
                    }
                } else if (extractSymbolFromPattern(module_env, pattern_idx, uri, &line_offsets, .variable)) |symbol| {
                    self.logDebug(.build, "symbols: found pattern symbol '{s}'", .{symbol.name});
                    try appendOwnedSymbol(allocator, &symbols, symbol);
                }
            }
        }
        self.logDebug(.build, "symbols: returning {} symbols", .{symbols.items.len});
        return symbols.toOwnedSlice(allocator);
    }

    // CompletionContext moved to completion/context.zig
    pub const CompletionContext = completion_context.CompletionContext;

    // detectCompletionContext and computeOffset moved to completion/context.zig

    /// Resolve a module alias to its real module name using import statements.
    /// Returns the input name if no alias match is found.
    fn resolveModuleAlias(module_env: *ModuleEnv, name: []const u8) []const u8 {
        if (std.mem.eql(u8, module_env.module_name, name)) return name;

        const import_statements_slice = module_env.store.sliceStatements(module_env.all_statements);
        for (import_statements_slice) |stmt_idx| {
            const stmt = module_env.store.getSourceStatement(stmt_idx);
            if (stmt != .s_import) continue;

            const import_stmt = stmt.s_import;
            if (import_stmt.alias_tok) |alias_tok| {
                const alias_name = module_env.common.idents.getText(alias_tok);
                if (std.mem.eql(u8, alias_name, name)) {
                    return module_env.common.idents.getText(import_stmt.module_name_tok);
                }
            }
        }

        return name;
    }

    /// Resolve a local binding's type var for chained access completion.
    fn resolveLocalBindingTypeVar(builder: *completion_builder.CompletionBuilder, module_env: *ModuleEnv, name: []const u8, name_start: u32, oom: *?Allocator.Error) ?types.Var {
        const bindings = noteOom(oom, builder.scopeBindings(module_env)) orelse return null;

        for (bindings) |binding| {
            const binding_name = module_env.getIdentText(binding.ident);
            if (!scope_map.ScopeMap.isVisibleAt(binding, name_start)) continue;
            if (std.mem.eql(u8, binding_name, name)) {
                return ModuleEnv.varFrom(binding.pattern_idx);
            }
        }

        if (module_lookup.findDefinitionByName(module_env, name)) |def_info| {
            return ModuleEnv.varFrom(def_info.pattern_idx);
        }

        return null;
    }

    /// Find the module env that should back module member resolution.
    fn findModuleEnvForCompletion(module_lookup_env: *BuildEnv, env: *BuildEnv, module_name: []const u8) ?*ModuleEnv {
        if (completion_builtins.isBuiltinType(module_name)) {
            return env.builtin_modules.builtin_module.env;
        }

        if (module_lookup_env.findModuleByName(module_name)) |mod_state| {
            if (mod_state.moduleEnv()) |mod_env| return mod_env;
        }

        return null;
    }

    /// Resolve the type variable for a dotted access chain (e.g., myrec.subrec).
    fn resolveAccessChainTypeVar(
        self: *SyntaxChecker,
        builder: *completion_builder.CompletionBuilder,
        module_env: *ModuleEnv,
        module_lookup_env: *BuildEnv,
        env: *BuildEnv,
        access_chain: []const u8,
        chain_start: u32,
        oom: *?Allocator.Error,
    ) ?struct { module_env: *ModuleEnv, type_var: types.Var } {
        var idx: usize = 0;
        const first = nextChainSegment(access_chain, idx) orelse return null;
        idx = first.next;

        if (first.segment.len == 0) return null;

        if (std.ascii.isUpper(first.segment[0])) {
            const resolved_module = resolveModuleAlias(module_env, first.segment);
            const resolved_env = findModuleEnvForCompletion(module_lookup_env, env, resolved_module) orelse module_env;
            const member = nextChainSegment(access_chain, idx) orelse return null;
            idx = member.next;

            // NOTE: Nested nominal/module members are often stored as qualified
            // identifiers (e.g. `MyType.Sub`). Prefer exact lookup first, then
            // try the qualified path and finally unqualified suffix matching.
            const def_info = findDefinitionForNamespaceMember(
                self.allocator,
                resolved_env,
                first.segment,
                member.segment,
                oom,
            ) orelse return null;
            var type_var = ModuleEnv.varFrom(def_info.pattern_idx);
            var namespace_prefix = std.ArrayList(u8).empty;
            defer namespace_prefix.deinit(self.allocator);
            noteOom(oom, namespace_prefix.appendSlice(self.allocator, first.segment)) orelse return null;
            noteOom(oom, namespace_prefix.append(self.allocator, '.')) orelse return null;
            noteOom(oom, namespace_prefix.appendSlice(self.allocator, member.segment)) orelse return null;

            while (nextChainSegment(access_chain, idx)) |segment| {
                idx = segment.next;

                // Prefer namespace/member traversal for uppercase segments before
                // falling back to structural field traversal.
                if (findDefinitionByQualifiedPrefix(self.allocator, resolved_env, namespace_prefix.items, segment.segment, oom)) |next_def| {
                    type_var = ModuleEnv.varFrom(next_def.pattern_idx);
                    noteOom(oom, namespace_prefix.append(self.allocator, '.')) orelse return null;
                    noteOom(oom, namespace_prefix.appendSlice(self.allocator, segment.segment)) orelse return null;
                    continue;
                }
                if (oom.* != null) return null;

                const next_var = builder.getFieldTypeVarFromTypeVar(resolved_env, type_var, segment.segment) orelse return null;
                type_var = next_var;

                noteOom(oom, namespace_prefix.append(self.allocator, '.')) orelse return null;
                noteOom(oom, namespace_prefix.appendSlice(self.allocator, segment.segment)) orelse return null;
            }

            return .{ .module_env = resolved_env, .type_var = type_var };
        }

        var type_var = resolveLocalBindingTypeVar(builder, module_env, first.segment, chain_start, oom) orelse return null;
        while (nextChainSegment(access_chain, idx)) |segment| {
            idx = segment.next;
            const next_var = builder.getFieldTypeVarFromTypeVar(module_env, type_var, segment.segment) orelse return null;
            type_var = next_var;
        }

        return .{ .module_env = module_env, .type_var = type_var };
    }

    /// Resolve a namespace member definition with progressively broader matching.
    ///
    /// This is tailored for completion on nested nominal/module namespaces where
    /// definitions may be stored either as unqualified names (`Sub`) or as
    /// qualified names (`MyType.Sub`).
    fn findDefinitionForNamespaceMember(
        allocator: Allocator,
        module_env: *ModuleEnv,
        namespace_prefix: []const u8,
        member_name: []const u8,
        oom: *?Allocator.Error,
    ) ?module_lookup.DefinitionInfo {
        if (module_lookup.findDefinitionByName(module_env, member_name)) |def_info| {
            return def_info;
        }

        return findDefinitionByQualifiedPrefix(allocator, module_env, namespace_prefix, member_name, oom);
    }

    /// Find a definition by building `prefix.member` and doing exact lookup.
    fn findDefinitionByQualifiedPrefix(
        allocator: Allocator,
        module_env: *ModuleEnv,
        prefix: []const u8,
        member_name: []const u8,
        oom: *?Allocator.Error,
    ) ?module_lookup.DefinitionInfo {
        const qualified = noteOom(oom, std.fmt.allocPrint(allocator, "{s}.{s}", .{ prefix, member_name })) orelse return null;
        defer allocator.free(qualified);
        return module_lookup.findDefinitionByName(module_env, qualified);
    }

    /// Get the next segment in a dotted access chain.
    fn nextChainSegment(chain: []const u8, start: usize) ?struct { segment: []const u8, next: usize } {
        if (start >= chain.len) return null;
        const dot_idx = std.mem.findScalarPos(u8, chain, start, '.') orelse chain.len;
        const segment = chain[start..dot_idx];
        const next = if (dot_idx < chain.len) dot_idx + 1 else chain.len;
        return .{ .segment = segment, .next = next };
    }

    /// Get the last segment in a dotted access chain.
    fn lastChainSegment(chain: []const u8) []const u8 {
        const dot_idx = std.mem.findScalarLast(u8, chain, '.') orelse return chain;
        if (dot_idx + 1 >= chain.len) return chain;
        return chain[dot_idx + 1 ..];
    }

    /// Extract the return type from a type variable.
    /// If the type is a function, returns its return type.
    /// Otherwise returns the type as-is (e.g., for tag constructors that are already the result type).
    fn extractReturnType(module_env: *ModuleEnv, type_var: types.Var) types.Var {
        const type_store = &module_env.types;
        var resolved = type_store.resolveVar(type_var);
        var content = resolved.desc.content;

        // Unwrap aliases first
        var steps: usize = 0;
        while (steps < 8) : (steps += 1) {
            if (std.meta.activeTag(content) != .alias) break;
            const backing_var = type_store.getAliasBackingVar(content.alias);
            resolved = type_store.resolveVar(backing_var);
            content = resolved.desc.content;
        }

        // If it's a function, return the return type
        if (content.unwrapFunc()) |func| {
            return func.ret;
        }

        // Otherwise return as-is (tag constructors, etc.)
        return type_var;
    }

    /// Get completion suggestions at a specific position in a document.
    /// Returns completions from the current module's exposed items and imports.
    /// If the build fails, still provides basic completions (builtin modules, types).
    pub fn getCompletionsAtPosition(
        self: *SyntaxChecker,
        uri: []const u8,
        override_text: ?[]const u8,
        line: u32,
        character: u32,
    ) QueryError!?completion_handler.CompletionResult {
        self.mutex.lockUncancelable(self.std_io);
        defer self.mutex.unlock(self.std_io);

        var build = try self.prepareDocumentBuild(uri, override_text);
        defer build.deinit();

        const env = build.env;

        self.logDebug(.completion, "completion: document {s} reused={}", .{ build.absolute_path, build.reused });
        self.logDebug(.completion, "completion: build_succeeded={}", .{build.build_succeeded});

        const build_has_reports = build.has_reports;

        // Detect completion context from source
        const source = override_text orelse "";
        const context = completion_context.detectCompletionContext(source, line, character);

        // Compute cursor offset for scope-based completions
        const cursor_offset = completion_context.computeOffset(source, line, character);

        // Collect completions based on context. The items and their strings
        // live in one arena that the result owns.
        var arena = base.SingleThreadArena.init(self.allocator);
        errdefer arena.deinit();
        var items: std.ArrayList(completion_handler.CompletionItem) = .empty;

        // Try to get the module environment for richer completions
        // ALWAYS try snapshot first for completion - typing usually produces incomplete code
        var used_snapshot = false;
        // Track which BuildEnv backs the chosen module_env_opt so module member
        // lookups stay consistent with snapshot/previous envs.
        var module_lookup_env: *BuildEnv = env;
        // The handle owning `module_env_opt`, which holds its scope map.
        var module_handle: *BuildEnvHandle = build.handle;
        const module_env_opt: ?*ModuleEnv = blk: {
            if (!build_has_reports) {
                if (build.getModuleEnv()) |module_env| {
                    break :blk module_env;
                }
            }

            if (self.snapshot_envs.get(build.absolute_path)) |snapshot_handle| {
                const snapshot_module_env = self.getModuleEnvByPathInEnv(snapshot_handle.envPtr(), build.absolute_path);
                if (snapshot_module_env) |module_env| {
                    used_snapshot = true;
                    module_lookup_env = snapshot_handle.envPtr();
                    module_handle = snapshot_handle;
                    break :blk module_env;
                }
            }

            // Fall back to previous build env if snapshot not available
            if (self.previous_build_env) |previous_handle| {
                const prev_module_env = self.getModuleEnvByPathInEnv(previous_handle.envPtr(), build.absolute_path);
                if (prev_module_env) |module_env| {
                    used_snapshot = true;
                    module_lookup_env = previous_handle.envPtr();
                    module_handle = previous_handle;
                    break :blk module_env;
                }
            }

            // Fall back to current build only if no snapshot available and build succeeded
            if (build.build_succeeded and !build_has_reports) {
                if (self.getModuleLookupHandle()) |lookup_handle| {
                    if (self.getModuleEnvByPathInEnv(lookup_handle.envPtr(), build.absolute_path)) |module_env| {
                        module_lookup_env = env;
                        module_handle = lookup_handle;
                        break :blk module_env;
                    }
                }

                module_lookup_env = env;
                break :blk build.getModuleEnv();
            }

            break :blk null;
        };

        self.logDebug(.completion, "completion: context={any}, module_env_opt={any}, build_succeeded={}, used_snapshot={}", .{ context, module_env_opt != null, build.build_succeeded, used_snapshot });

        // Initialize CompletionBuilder for deduplication and organized completion item building
        // Provide the builtin module env so completion can resolve builtin method data.
        var builder = completion_builder.CompletionBuilder.initWithDebug(self.allocator, arena.allocator(), self.std_io, &items, env.builtin_modules.builtin_module.env, module_handle, self.debug, self.log_file);
        defer builder.deinit();

        switch (context) {
            .after_module_dot => |module_name| {
                self.logDebug(.completion, "completion: after_module_dot for '{s}'", .{module_name});
                var resolved_module_name = module_name;
                if (module_env_opt) |module_env| {
                    resolved_module_name = resolveModuleAlias(module_env, module_name);
                }
                // Get completions from the specified module
                try builder.addModuleMemberCompletions(module_lookup_env, resolved_module_name, module_env_opt);

                // Always add tag completions for nominal types, not just as fallback.
                // This handles e.g. `Record.` where Record is both a module and a nominal type.
                if (module_env_opt) |module_env| {
                    const added = try builder.addTagCompletionsForNominalType(module_env, module_name, null);
                    if (added) {} else {}
                }
            },
            .after_value_dot => |value_dot| {
                self.logDebug(.completion, "completion: after_value_dot for '{s}' at offset {d}", .{ value_dot.access_chain, value_dot.receiver_segment_start });
                if (module_env_opt) |module_env| {
                    var chain_resolved = false;
                    var chain_oom: ?Allocator.Error = null;
                    if (resolveAccessChainTypeVar(self, &builder, module_env, module_lookup_env, env, value_dot.access_chain, value_dot.chain_start, &chain_oom)) |resolved| {
                        chain_resolved = true;
                        try builder.addFieldsFromTypeVar(resolved.module_env, resolved.type_var);
                        try builder.addTupleIndexCompletions(resolved.module_env, resolved.type_var);
                        try builder.addMethodsFromTypeVar(resolved.module_env, resolved.type_var);
                    }
                    if (chain_oom) |err| return err;

                    // When the chain starts with an uppercase identifier and
                    // type-based traversal fails, try namespace-style member
                    // completion from qualified definition names.
                    var namespace_resolved = false;
                    if (!chain_resolved and value_dot.access_chain.len > 0 and std.ascii.isUpper(value_dot.access_chain[0])) {
                        namespace_resolved = try builder.addNamespaceMemberCompletions(module_env, value_dot.access_chain);
                    }

                    if (!chain_resolved and !namespace_resolved) {
                        const variable_name = lastChainSegment(value_dot.access_chain);
                        const variable_start = value_dot.receiver_segment_start;

                        // A prior complete snapshot may have a field-access node at
                        // this position. Its receiver type remains useful for this
                        // incomplete value-dot prefix; it does not select field or
                        // method semantics. Otherwise, query the preceding expression.
                        var resolved_type_var: ?types.Var = null;
                        if (cir_queries.findFieldAccessReceiverTypeVar(module_env, cursor_offset)) |type_var| {
                            resolved_type_var = type_var;
                        }
                        if (resolved_type_var == null and value_dot.dot_offset > 0) {
                            if (cir_queries.findExprEndingAt(module_env, value_dot.dot_offset)) |type_at| {
                                resolved_type_var = type_at.type_var;
                            }
                        }
                        // When using snapshot, cursor positions don't correspond to snapshot CIR
                        // So we must look up by name instead of analyzing the dot expression
                        if (used_snapshot or resolved_type_var == null) {
                            self.logDebug(.completion, "completion: using name-based lookup (snapshot={}, or receiver-type lookup failed)", .{used_snapshot});
                            try builder.addRecordFieldCompletions(module_env, variable_name, variable_start);
                            self.logDebug(.completion, "completion: after addRecordFieldCompletions, items={d}", .{items.items.len});
                            try builder.addMethodCompletions(module_env, variable_name, variable_start);
                            self.logDebug(.completion, "completion: after addMethodCompletions, items={d}", .{items.items.len});
                        } else if (resolved_type_var) |type_var| {
                            self.logDebug(.completion, "completion: using CIR-based lookup with type_var={}", .{type_var});
                            try builder.addFieldsFromTypeVar(module_env, type_var);
                            try builder.addTupleIndexCompletions(module_env, type_var);
                            try builder.addMethodsFromTypeVar(module_env, type_var);
                        }
                    }
                } else {
                    self.logDebug(.completion, "completion: NO module_env for value-dot completions", .{});
                }
            },
            .after_receiver_dot => |info| {
                // Use CIR to resolve receiver types for chained calls (e.g., value.func().).
                // This avoids brittle text parsing and keeps completion tied to the AST.
                if (module_env_opt) |module_env| {
                    // A prior complete snapshot may have a field access at this
                    // position. Use only its receiver type for the unfinished
                    // prefix; field and method candidates remain independent.
                    var resolved_type_var: ?types.Var = null;
                    if (cir_queries.findFieldAccessReceiverTypeVar(module_env, cursor_offset)) |type_var| {
                        resolved_type_var = type_var;
                    }
                    if (resolved_type_var == null and info.dot_offset > 0) {
                        if (cir_queries.findExprEndingAt(module_env, info.dot_offset)) |type_at| {
                            resolved_type_var = type_at.type_var;
                        }
                    }

                    if (used_snapshot or resolved_type_var == null) {
                        // CIR-based lookup failed or used snapshot (offsets don't match).
                        // Fall back to resolving the call chain textually.
                        if (info.call_chain) |call_chain| {
                            self.logDebug(.completion, "completion: after_receiver_dot fallback using call_chain='{s}'", .{call_chain});
                            var chain_oom: ?Allocator.Error = null;
                            if (resolveAccessChainTypeVar(self, &builder, module_env, module_lookup_env, env, call_chain, info.chain_start, &chain_oom)) |resolved| {
                                const ret_type = extractReturnType(resolved.module_env, resolved.type_var);
                                try builder.addFieldsFromTypeVar(resolved.module_env, ret_type);
                                try builder.addTupleIndexCompletions(resolved.module_env, ret_type);
                                try builder.addMethodsFromTypeVar(resolved.module_env, ret_type);
                            }
                            if (chain_oom) |err| return err;
                        } else if (resolved_type_var) |type_var| {
                            try builder.addFieldsFromTypeVar(module_env, type_var);
                            try builder.addTupleIndexCompletions(module_env, type_var);
                            try builder.addMethodsFromTypeVar(module_env, type_var);
                        } else {
                            self.logDebug(.completion, "completion: after_receiver_dot no CIR receiver type found and no call_chain", .{});
                        }
                    } else if (resolved_type_var) |type_var| {
                        self.logDebug(.completion, "completion: after_receiver_dot using CIR type_var={}", .{type_var});
                        try builder.addFieldsFromTypeVar(module_env, type_var);
                        try builder.addTupleIndexCompletions(module_env, type_var);
                        try builder.addMethodsFromTypeVar(module_env, type_var);
                    }
                } else {
                    self.logDebug(.completion, "completion: NO module_env for receiver dot completions", .{});
                }
            },
            .after_colon => {
                // Type annotation context - add type names
                if (module_env_opt) |module_env| {
                    try builder.addTypeCompletions(module_env);
                    try builder.addModuleNameCompletions(module_env);
                }
                try builder.addTypeCompletionsFromEnv(env);
                try builder.addModuleNameCompletionsFromEnv(env);
            },
            .expression => {
                // General expression context - add local definitions + module names + structural tags + nominal types
                if (module_env_opt) |module_env| {
                    try builder.addLocalCompletions(module_env, cursor_offset);
                    try builder.addModuleNameCompletions(module_env);
                    try builder.addAmbientTagCompletions(module_env);
                    try builder.addTypeCompletions(module_env);
                }
                try builder.addModuleNameCompletionsFromEnv(env);
            },
        }

        // Keep completion payloads bounded so request/response processing
        // remains robust even when environments expose very large symbol sets.
        const max_completion_items: usize = 512;
        if (items.items.len > max_completion_items) {
            items.items.len = max_completion_items;
        }

        return .{
            .items = items.items,
            .is_incomplete = false,
            .arena = arena,
        };
    }
};

const completion_handler = @import("handlers/completion.zig");
const document_symbol_handler = @import("handlers/document_symbol.zig");
const pos = @import("position.zig");

// Position utilities moved to position.zig

fn appendOwnedSymbol(
    allocator: Allocator,
    symbols: *std.ArrayList(document_symbol_handler.SymbolInformation),
    symbol: document_symbol_handler.SymbolInformation,
) Allocator.Error!void {
    const owned_name = try allocator.dupe(u8, symbol.name);
    try symbols.append(allocator, .{
        .name = owned_name,
        .kind = symbol.kind,
        .location = .{
            .uri = symbol.location.uri,
            .range = symbol.location.range,
        },
    });
}

fn symbolFromRegion(
    name: []const u8,
    kind: document_symbol_handler.SymbolKind,
    uri: []const u8,
    region: Region,
    line_offsets: *const pos.LineOffsets,
) document_symbol_handler.SymbolInformation {
    return .{
        .name = name,
        .kind = kind,
        .location = .{
            .uri = uri,
            .range = .{
                .start = pos.offsetToPosition(region.start.offset, line_offsets),
                .end = pos.offsetToPosition(region.end.offset, line_offsets),
            },
        },
    };
}

fn extractSymbolFromPattern(
    module_env: *ModuleEnv,
    pattern_idx: CIR.Pattern.Idx,
    uri: []const u8,
    line_offsets: *const pos.LineOffsets,
    kind: document_symbol_handler.SymbolKind,
) ?document_symbol_handler.SymbolInformation {
    const ident_idx = module_lookup.extractIdentFromPattern(&module_env.store, pattern_idx) orelse return null;
    const name = module_env.getIdentText(ident_idx);
    if (name.len == 0) return null;

    return symbolFromRegion(
        name,
        kind,
        uri,
        module_env.store.getPatternRegion(pattern_idx),
        line_offsets,
    );
}

fn extractSymbolFromTypeDecl(
    module_env: *ModuleEnv,
    header_idx: CIR.TypeHeader.Idx,
    stmt_idx: CIR.Statement.Idx,
    uri: []const u8,
    line_offsets: *const pos.LineOffsets,
    kind: document_symbol_handler.SymbolKind,
) ?document_symbol_handler.SymbolInformation {
    const header = module_env.store.getTypeHeader(header_idx);
    const name = module_env.getIdentText(header.relative_name);
    if (name.len == 0) return null;

    return symbolFromRegion(
        name,
        kind,
        uri,
        module_env.store.getStatementRegion(stmt_idx),
        line_offsets,
    );
}

fn extractSymbolFromDecl(
    module_env: *ModuleEnv,
    pattern_idx: CIR.Pattern.Idx,
    expr_idx: CIR.Expr.Idx,
    _: []const u8,
    uri: []const u8,
    line_offsets: *const pos.LineOffsets,
) ?document_symbol_handler.SymbolInformation {
    // Check if RHS is a function
    const expr = module_env.store.getSourceExpr(expr_idx);
    const expr_tag = std.meta.activeTag(expr);
    const is_function = expr_tag == .e_closure or expr_tag == .e_lambda or expr_tag == .e_hosted_lambda;

    return extractSymbolFromPattern(
        module_env,
        pattern_idx,
        uri,
        line_offsets,
        if (is_function) .function else .variable,
    );
}

/// How much of a rendered type an inlay hint shows.
///
/// A hint is drawn inside the line it annotates, so a long one pushes the code
/// off screen. Roc's inferred types can be far longer than the code they
/// describe—a generic function carries its whole `where` clause—so the
/// label is cut and hovering the same name gives the type in full.
const max_inlay_label_bytes = 56;

/// Cut a rendered type to `max_inlay_label_bytes`, never mid-codepoint.
fn truncateTypeLabel(rendered: []const u8) []const u8 {
    if (rendered.len <= max_inlay_label_bytes) return rendered;

    var end: usize = max_inlay_label_bytes;
    // Back off any UTF-8 continuation bytes so the cut lands on a boundary.
    while (end > 0 and (rendered[end] & 0xC0) == 0x80) : (end -= 1) {}
    return rendered[0..end];
}

test "bidi diagnostic range uses original UTF-16 source positions" {
    const source = "# \u{1F642} \u{5D0}\u{5D1}\u{202E}\n";
    const start = std.mem.find(u8, source, "\u{202E}").?;
    var report = try reporting.Report.init(std.testing.allocator, "Bidi Test", "A control is forbidden.", .runtime_error, .source);
    defer report.deinit();
    try report.document.addSourceRegion(.{
        .start_line_idx = 0,
        .start_col_idx = @intCast(start),
        .end_line_idx = 0,
        .end_col_idx = @intCast(start + "\u{202E}".len),
    }, .error_highlight, "Probe.roc", source, &.{0});
    const range = SyntaxChecker.rangeFromReport(report);
    try std.testing.expectEqual(@as(u32, 0), range.start.line);
    try std.testing.expectEqual(@as(u32, 7), range.start.character);
    try std.testing.expectEqual(@as(u32, 8), range.end.character);
}

//! LSP server implementation that routes requests and notifications to handlers.

const std = @import("std");
const Allocator = std.mem.Allocator;
const builtin = @import("builtin");
const CacheConfig = @import("compile").CacheConfig;
const CacheDirError = @import("compile").config.CacheDirError;
const CoreCtx = @import("ctx").CoreCtx;
const protocol = @import("protocol.zig");
const makeTransport = @import("transport.zig").Transport;
const DocumentStore = @import("document_store.zig").DocumentStore;
const DebugFlags = @import("debug.zig").DebugFlags;
const Diagnostics = @import("diagnostics.zig");
const Contributions = @import("diagnostic_contributions.zig").Contributions;
const uri_util = @import("uri.zig");
const compile = @import("compile");
const base = @import("base");
const watch = @import("watch");
const inbox_mod = @import("inbox.zig");

/// Optional deterministic observation and failure controls for live-server tests.
pub const TestHooks = struct {
    pub const Boundary = enum { after_check, before_registration, after_registration, drained };
    context: ?*anyopaque = null,
    boundary: ?*const fn (?*anyopaque, Boundary) void = null,
    reconcile_requested: std.atomic.Value(usize) = .init(0),
    reconcile_acknowledged: std.atomic.Value(usize) = .init(0),
    checks: std.atomic.Value(usize) = .init(0),
    publications: std.atomic.Value(usize) = .init(0),
    fail_startup: std.atomic.Value(bool) = .init(false),
    fail_replacement: std.atomic.Value(bool) = .init(false),
    fail_runtime: std.atomic.Value(bool) = .init(false),
    after_resolution: @FieldType(compile.BuildEnv, "after_resolution") = null,
};

/// TODO
pub const DebugOptions = struct {
    transport: bool = false,
    build: bool = false,
    syntax: bool = false,
    server: bool = false,
};
const initialize_handler_mod = @import("handlers/initialize.zig");
const shutdown_handler_mod = @import("handlers/shutdown.zig");
const did_open_handler_mod = @import("handlers/did_open.zig");
const did_change_handler_mod = @import("handlers/did_change.zig");
const did_close_handler_mod = @import("handlers/did_close.zig");
const semantic_tokens_handler_mod = @import("handlers/semantic_tokens.zig");
const hover_handler_mod = @import("handlers/hover.zig");
const definition_handler_mod = @import("handlers/definition.zig");
const formatting_handler_mod = @import("handlers/formatting.zig");
const document_symbol_handler_mod = @import("handlers/document_symbol.zig");
const folding_range_handler_mod = @import("handlers/folding_range.zig");
const selection_range_handler_mod = @import("handlers/selection_range.zig");
const document_highlight_handler_mod = @import("handlers/document_highlight.zig");
const completion_handler_mod = @import("handlers/completion.zig");
const rename_handler_mod = @import("handlers/rename.zig");
const references_handler_mod = @import("handlers/references.zig");
const inlay_hint_handler_mod = @import("handlers/inlay_hint.zig");
const code_action_handler_mod = @import("handlers/code_action.zig");

const log = std.log.scoped(.roc_lsp_server);

/// Errors that can occur while opening the optional LSP debug log.
pub const CreateLogFileError = Allocator.Error || std.Io.File.OpenError || std.Io.Dir.CreateDirPathError || CacheDirError;
/// Errors that can occur while running the LSP server over standard IO.
pub const RunWithStdIoError = CreateLogFileError || std.Io.File.Reader.Error || std.Io.ConcurrentError || error{
    EndOfStream,
    HeaderTooLong,
    InvalidHeader,
    MissingContentLength,
    PayloadTooLarge,
    WriteFailed,
};

/// Factory for the Roc LSP server. Handles the state and request handlers.
pub fn Server(comptime ReaderType: type, comptime WriterType: type) type {
    const SyntaxChecker = @import("syntax.zig").SyntaxChecker;
    return ServerWithSyntaxDriver(ReaderType, WriterType, SyntaxChecker);
}

/// Factory for tests that need the server without the compiler-backed checker.
pub fn ServerWithSyntaxDriver(comptime ReaderType: type, comptime WriterType: type, comptime SyntaxDriverType: type) type {
    return struct {
        const Self = @This();
        const TransportType = makeTransport(ReaderType, WriterType);
        const HandlerError = Allocator.Error || error{WriteFailed};
        const NotificationError = Allocator.Error || error{WriteFailed};
        const PayloadError = HandlerError || NotificationError;
        /// Errors that terminate the server because input or output can no longer be processed reliably.
        pub const RunError = TransportType.ReadMessageError || PayloadError || std.Io.ConcurrentError;
        const InboxType = inbox_mod.Inbox(TransportType.ReadMessageError);
        const RunSyntaxCheckError = SyntaxDriverType.CheckError || Allocator.Error || error{WriteFailed};
        const HandlerFn = fn (*Self, *protocol.JsonId, ?std.json.Value) HandlerError!void;
        const HandlerRegistration = struct {
            call: *const HandlerFn,
            requires_check: bool,
        };
        const NotificationFn = fn (*Self, ?std.json.Value) NotificationError!void;
        const NotificationPtr = *const NotificationFn;
        const InitializeHandler = initialize_handler_mod.handler(Self);
        const ShutdownHandler = shutdown_handler_mod.handler(Self);
        const SemanticTokensHandler = semantic_tokens_handler_mod.handler(Self);
        const HoverHandler = hover_handler_mod.handler(Self);
        const DefinitionHandler = definition_handler_mod.handler(Self);
        const FormattingHandler = formatting_handler_mod.handler(Self);
        const DocumentSymbolHandler = document_symbol_handler_mod.handler(Self);
        const FoldingRangeHandler = folding_range_handler_mod.handler(Self);
        const SelectionRangeHandler = selection_range_handler_mod.handler(Self);
        const DocumentHighlightHandler = document_highlight_handler_mod.handler(Self);
        const CompletionHandler = completion_handler_mod.handler(Self);
        const RenameHandler = rename_handler_mod.handler(Self);
        const PrepareRenameHandler = rename_handler_mod.prepareHandler(Self);
        const ReferencesHandler = references_handler_mod.handler(Self);
        const InlayHintHandler = inlay_hint_handler_mod.handler(Self);
        const CodeActionHandler = code_action_handler_mod.handler(Self);
        const request_handlers = std.StaticStringMap(HandlerRegistration).initComptime(.{
            .{ "initialize", HandlerRegistration{ .call = &InitializeHandler.call, .requires_check = false } },
            .{ "shutdown", HandlerRegistration{ .call = &ShutdownHandler.call, .requires_check = false } },
            .{ "textDocument/semanticTokens/full", HandlerRegistration{ .call = &SemanticTokensHandler.call, .requires_check = true } },
            .{ "textDocument/hover", HandlerRegistration{ .call = &HoverHandler.call, .requires_check = true } },
            .{ "textDocument/definition", HandlerRegistration{ .call = &DefinitionHandler.call, .requires_check = true } },
            .{ "textDocument/formatting", HandlerRegistration{ .call = &FormattingHandler.call, .requires_check = false } },
            .{ "textDocument/documentSymbol", HandlerRegistration{ .call = &DocumentSymbolHandler.call, .requires_check = true } },
            .{ "textDocument/foldingRange", HandlerRegistration{ .call = &FoldingRangeHandler.call, .requires_check = false } },
            .{ "textDocument/selectionRange", HandlerRegistration{ .call = &SelectionRangeHandler.call, .requires_check = false } },
            .{ "textDocument/documentHighlight", HandlerRegistration{ .call = &DocumentHighlightHandler.call, .requires_check = true } },
            .{ "textDocument/completion", HandlerRegistration{ .call = &CompletionHandler.call, .requires_check = true } },
            .{ "textDocument/rename", HandlerRegistration{ .call = &RenameHandler.call, .requires_check = true } },
            .{ "textDocument/prepareRename", HandlerRegistration{ .call = &PrepareRenameHandler.call, .requires_check = true } },
            .{ "textDocument/references", HandlerRegistration{ .call = &ReferencesHandler.call, .requires_check = true } },
            .{ "textDocument/inlayHint", HandlerRegistration{ .call = &InlayHintHandler.call, .requires_check = true } },
            .{ "textDocument/codeAction", HandlerRegistration{ .call = &CodeActionHandler.call, .requires_check = true } },
        });
        const DidOpenHandler = did_open_handler_mod.handler(Self);
        const DidChangeHandler = did_change_handler_mod.handler(Self);
        const DidCloseHandler = did_close_handler_mod.handler(Self);
        const notification_handlers = std.StaticStringMap(NotificationPtr).initComptime(.{
            .{ "textDocument/didOpen", &DidOpenHandler.call },
            .{ "textDocument/didChange", &DidChangeHandler.call },
            .{ "textDocument/didClose", &DidCloseHandler.call },
        });

        allocator: std.mem.Allocator,
        std_io: std.Io,
        transport: TransportType,
        client: protocol.ClientState = .{},
        state: State = .waiting_for_initialize,
        doc_store: DocumentStore,
        syntax_checker: SyntaxDriverType,
        diagnostic_contributions: Contributions = .{},
        root_inputs: std.StringHashMapUnmanaged(RootInputs) = .empty,
        watcher: ?*watch.Watcher = null,
        watch_failed: bool = false,
        /// True when the watcher reported an uninstalled coverage change, such
        /// as a watched ancestor appearing or vanishing. Persists across
        /// failed, skipped, or empty checks until `installCoverage` updates
        /// watch state.
        coverage_dirty: bool = false,
        /// True after client input reaches EOF. Draining checks still publish
        /// diagnostics, and `installCoverage` skips starting a watcher.
        input_ended: bool = false,
        registration_count: usize = 0,
        test_hooks: ?*TestHooks = null,
        diagnostic_uris: std.StringHashMapUnmanaged(void) = .empty,
        inbox: InboxType,
        /// Open documents whose text changed since they were last checked, in
        /// the order they changed. Owns its keys.
        scheduled_checks: std.StringArrayHashMapUnmanaged(void) = .empty,
        log_file: ?std.Io.File = null,
        debug: DebugFlags,

        /// Consumed watch inputs for an open root and the exact target path
        /// that identifies its buffer-backed input.
        const RootInputs = struct { path: [:0]const u8, inputs: []const compile.watch_inputs.Input };

        pub fn wakeForTesting(self: *Self) void {
            self.inbox.noteInputsChanged();
        }

        fn boundary(self: *Self, point: TestHooks.Boundary) void {
            if (self.test_hooks) |hooks| if (hooks.boundary) |call| call(hooks.context, point);
        }

        fn freeRootInputs(self: *Self, root: RootInputs) void {
            self.allocator.free(root.path);
            compile.watch_inputs.deinit(self.allocator, root.inputs);
        }

        pub fn stopWatching(self: *Self) void {
            if (self.watcher) |watcher| watcher.deinit();
            self.watcher = null;
        }

        pub const server_name = "roc-lsp";
        pub const version = "0.1";

        pub const State = enum {
            waiting_for_initialize,
            waiting_for_initialized,
            running,
            shutdown,
            exit_success,
            exit_failure,
        };

        pub fn init(
            allocator: std.mem.Allocator,
            std_io: std.Io,
            reader: ReaderType,
            writer: WriterType,
            log_file: ?std.Io.File,
            debug_options: DebugOptions,
        ) Allocator.Error!Self {
            const flags = DebugFlags{
                .build = debug_options.build,
                .syntax = debug_options.syntax,
                .server = debug_options.server,
            };
            var syntax_checker = SyntaxDriverType.init(allocator, std_io, flags, log_file);
            if (@hasDecl(SyntaxDriverType, "setRootOwnedPublication")) syntax_checker.setRootOwnedPublication();
            return .{
                .allocator = allocator,
                .std_io = std_io,
                .transport = TransportType.init(allocator, std_io, reader, writer, if (debug_options.transport) log_file else null),
                .doc_store = DocumentStore.init(allocator),
                .syntax_checker = syntax_checker,
                .inbox = InboxType.init(allocator, std_io),
                .log_file = log_file,
                .debug = flags,
            };
        }

        pub fn deinit(self: *Self) void {
            self.stopWatching();
            var roots = self.root_inputs.iterator();
            while (roots.next()) |entry| {
                self.allocator.free(entry.key_ptr.*);
                self.freeRootInputs(entry.value_ptr.*);
            }
            self.root_inputs.deinit(self.allocator);
            self.diagnostic_contributions.deinit(self.allocator);
            var uris = self.diagnostic_uris.keyIterator();
            while (uris.next()) |uri| self.allocator.free(uri.*);
            self.diagnostic_uris.deinit(self.allocator);
            self.client.deinit(self.allocator);
            self.transport.deinit();
            self.doc_store.deinit();
            self.syntax_checker.deinit();
            self.inbox.deinit();
            for (self.scheduled_checks.keys()) |uri| self.allocator.free(uri);
            self.scheduled_checks.deinit(self.allocator);
        }

        fn watchCallback(context: ?*anyopaque, _: watch.WatchEvent) void {
            const self: *Self = @ptrCast(@alignCast(context.?));
            self.inbox.noteInputsChanged();
        }

        fn reportWatchFailure(self: *Self) (Allocator.Error || error{WriteFailed})!void {
            self.stopWatching();
            self.watch_failed = true;
            self.coverage_dirty = false;
            try self.transport.sendJson(.{
                .jsonrpc = "2.0",
                .method = "window/showMessage",
                .params = .{ .type = @as(u8, 1), .message = "Compiler-input watching failed; live diagnostics are unavailable. Ordinary document checking remains available." },
            });
        }

        fn installCoverage(self: *Self) (Allocator.Error || error{WriteFailed})!void {
            if (self.watch_failed or self.state != .running or self.input_ended) return;
            var paths: std.StringHashMapUnmanaged(void) = .empty;
            defer paths.deinit(self.allocator);
            var roots = self.root_inputs.valueIterator();
            while (roots.next()) |root| for (root.inputs) |input| {
                if (!std.mem.eql(u8, input.path, root.path)) try paths.put(self.allocator, input.path, {});
            };
            const list = try self.allocator.alloc([]const u8, paths.count());
            defer self.allocator.free(list);
            var keys = paths.keyIterator();
            var i: usize = 0;
            while (keys.next()) |key| : (i += 1) list[i] = key.*;
            if (list.len == 0) {
                self.stopWatching();
                self.coverage_dirty = false;
                self.inbox.noteInputsChanged();
                return;
            }
            self.boundary(.before_registration);
            if (self.test_hooks) |hooks| {
                const fail = if (self.registration_count == 0) hooks.fail_startup.load(.seq_cst) else hooks.fail_replacement.load(.seq_cst);
                if (fail) return self.reportWatchFailure();
            }
            self.registration_count += 1;
            const replacement = watch.Watcher.initInputs(self.allocator, self.std_io, list, self, watchCallback) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                else => return self.reportWatchFailure(),
            };
            replacement.start() catch |err| switch (err) {
                error.OutOfMemory => {
                    replacement.deinit();
                    return error.OutOfMemory;
                },
                else => {
                    replacement.deinit();
                    return self.reportWatchFailure();
                },
            };
            self.stopWatching();
            self.watcher = replacement;
            self.coverage_dirty = false;
            self.boundary(.after_registration);
            // Compare every consumed state after registration, including repeated
            // observations of the same path. No later native event is required.
            self.inbox.noteInputsChanged();
        }

        fn inputChanged(self: *Self, input: compile.watch_inputs.Input) Allocator.Error!bool {
            // Match `CoreCtx.osReadFile`'s size cap and error classification so
            // oversized or unreadable files keep matching `.unreadable`.
            const bytes = std.Io.Dir.cwd().readFileAlloc(self.std_io, input.path, self.allocator, .limited(CoreCtx.max_file_size)) catch |err| switch (base.read_file_failure.kind(err)) {
                .out_of_memory => return error.OutOfMemory,
                .file_not_found => {
                    const current: compile.watch_inputs.State = .missing;
                    return std.meta.activeTag(current) != std.meta.activeTag(input.state);
                },
                .other => {
                    const current: compile.watch_inputs.State = .unreadable;
                    return std.meta.activeTag(current) != std.meta.activeTag(input.state);
                },
            };
            defer self.allocator.free(bytes);
            return switch (input.state) {
                .hash => |hash| !std.mem.eql(u8, &hash, &base.SourceDigest.of(bytes).bytes),
                .missing, .unreadable => true,
            };
        }

        fn refreshInputs(self: *Self) (Allocator.Error || error{WriteFailed})!void {
            if (self.state != .running) {
                self.stopWatching();
                return;
            }
            if (!self.watch_failed) {
                if (self.test_hooks) |hooks| if (hooks.fail_runtime.load(.seq_cst)) return self.reportWatchFailure();
            }
            // A request arriving during comparison needs a later pass. Never
            // acknowledge a generation first observed after reading the inputs.
            const reconcile_generation = if (self.test_hooks) |hooks| hooks.reconcile_requested.load(.seq_cst) else 0;
            if (self.watcher) |watcher| {
                if (watcher.hasBackendFailed()) return self.reportWatchFailure();
                if (watcher.takeCoverageChange()) self.coverage_dirty = true;
                // Drain native dirty flags; consumed-state comparison below is the
                // authority, not notification counts or path metadata.
                for (watcher.paths, 0..) |_, index| _ = watcher.takeInputChange(index);
            }
            var changed: std.ArrayList([]const u8) = .empty;
            defer {
                for (changed.items) |uri| self.allocator.free(uri);
                changed.deinit(self.allocator);
            }
            var roots = self.root_inputs.iterator();
            while (roots.next()) |entry| {
                for (entry.value_ptr.inputs) |input| {
                    if (std.mem.eql(u8, input.path, entry.value_ptr.path)) continue;
                    if (try self.inputChanged(input)) {
                        // Reserve capacity before duplicating so `changed` owns
                        // the duplicate immediately.
                        try changed.ensureUnusedCapacity(self.allocator, 1);
                        changed.appendAssumeCapacity(try self.allocator.dupe(u8, entry.key_ptr.*));
                        break;
                    }
                }
            }
            for (changed.items) |uri| {
                const pending = try self.allocator.alloc(Diagnostics.PublishDiagnostics, 0);
                errdefer self.allocator.free(pending);
                try self.diagnostic_contributions.replace(self.allocator, uri, pending);
            }
            if (changed.items.len != 0) {
                if (@hasDecl(SyntaxDriverType, "invalidateDocument")) try self.syntax_checker.invalidateDocument();
            }
            for (changed.items) |uri| {
                if (self.doc_store.get(uri) == null) continue;
                try self.onDocumentChanged(uri);
            }
            // When `changed` is non-empty, `checkScheduledDocument` installs
            // pending coverage after the scheduled check finishes.
            if (self.coverage_dirty and changed.items.len == 0) try self.installCoverage();
            if (changed.items.len == 0 and !self.coverage_dirty and self.scheduled_checks.count() == 0 and !self.inbox.inputsChangePending()) {
                if (self.test_hooks) |hooks| hooks.reconcile_acknowledged.store(reconcile_generation, .seq_cst);
                self.boundary(.drained);
            }
        }

        /// Serve until the client exits or its input ends. A reader task
        /// receives messages while this task handles them and checks
        /// documents, so an edit that arrives during a check cancels that
        /// check when it makes the check stale.
        pub fn run(self: *Self) RunError!void {
            var reader = try std.Io.concurrent(self.std_io, readMessages, .{self});
            defer {
                if (comptime @hasDecl(ReaderType, "cancel")) self.transport.reader.cancel();
                reader.cancel(self.std_io);
                self.stopWatching();
            }

            while (self.state != .exit_success and self.state != .exit_failure) {
                switch (self.inbox.next(self.hasScheduledChecks())) {
                    .message => |message| {
                        var owned = message;
                        defer owned.deinit(self.allocator);
                        try self.handleMessage(&owned);
                        if (self.state == .shutdown) self.stopWatching();
                    },
                    .inputs_changed => try self.refreshInputs(),
                    .idle => try self.runScheduledCheck(),
                    .ended => |maybe_err| {
                        if (maybe_err) |err| return err;
                        return self.drainAfterInputEnded();
                    },
                }
            }
        }

        /// Drain scheduled checks after clean client EOF without starting a
        /// watcher. No further client message can make these checks stale.
        fn drainAfterInputEnded(self: *Self) (Allocator.Error || error{WriteFailed})!void {
            self.input_ended = true;
            self.stopWatching();
            while (self.hasScheduledChecks()) {
                const uri = self.scheduled_checks.keys()[0];
                try self.checkScheduledDocument(uri, .uncancelable);
            }
        }

        /// The reader task: receive messages until the input ends or the
        /// server cancels this task.
        fn readMessages(self: *Self) void {
            while (true) {
                if (!self.transport.hasBufferedInput()) self.inbox.noteWaiting();
                const payload = self.transport.readMessage() catch |err| switch (err) {
                    error.EndOfStream => return self.inbox.finish(null),
                    else => return self.inbox.finish(err),
                };
                var message = inbox_mod.Message.init(self.allocator, payload) catch |err| return self.inbox.finish(err);
                self.inbox.push(message) catch |err| {
                    message.deinit(self.allocator);
                    return self.inbox.finish(err);
                };
            }
        }

        fn handleMessage(self: *Self, message: *const inbox_mod.Message) PayloadError!void {
            const parsed = message.parsed orelse {
                try self.sendError(null, .parse_error, "parse error");
                return;
            };

            const root = parsed.value;
            if (std.meta.activeTag(root) != .object) {
                try self.sendError(null, .invalid_request, "invalid request");
                return;
            }
            const obj = root.object;

            var maybe_id: ?protocol.JsonId = if (obj.get("id")) |id_node|
                protocol.JsonId.fromJsonValue(self.allocator, id_node) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.InvalidIdType => {
                        try self.sendError(null, .invalid_request, "invalid request");
                        return;
                    },
                }
            else
                null;
            defer if (maybe_id) |*id| id.deinit(self.allocator);

            const jsonrpc_value = obj.get("jsonrpc") orelse {
                try self.sendInvalidRequest(if (maybe_id) |*id| id else null);
                return;
            };
            if (std.meta.activeTag(jsonrpc_value) != .string or !std.mem.eql(u8, jsonrpc_value.string, "2.0")) {
                try self.sendInvalidRequest(if (maybe_id) |*id| id else null);
                return;
            }

            const method_value = obj.get("method") orelse {
                try self.sendInvalidRequest(if (maybe_id) |*id| id else null);
                return;
            };
            if (std.meta.activeTag(method_value) != .string) {
                try self.sendInvalidRequest(if (maybe_id) |*id| id else null);
                return;
            }
            const method = method_value.string;

            if (obj.get("params")) |params| {
                switch (std.meta.activeTag(params)) {
                    .object, .array => {},
                    .null, .bool, .integer, .float, .number_string, .string => {
                        try self.sendInvalidRequest(if (maybe_id) |*id| id else null);
                        return;
                    },
                }
            }

            if (maybe_id) |*id| {
                try self.handleRequest(method, id, obj.get("params"));
            } else {
                try self.handleNotification(method, obj.get("params"));
            }
        }

        fn handleRequest(self: *Self, method: []const u8, id: *protocol.JsonId, maybe_params: ?std.json.Value) HandlerError!void {
            switch (self.state) {
                .waiting_for_initialize => if (!std.mem.eql(u8, method, "initialize")) {
                    try self.sendError(id, .server_not_initialized, "server not initialized");
                    return;
                },
                .waiting_for_initialized => if (!std.mem.eql(u8, method, "initialize")) {
                    try self.sendError(id, .server_not_initialized, "server not initialized");
                    return;
                },
                .running => {},
                .shutdown, .exit_success, .exit_failure => {
                    try self.sendError(id, .invalid_request, "server is shutting down");
                    return;
                },
            }

            if (request_handlers.get(method)) |handler| {
                if (handler.requires_check) try self.refreshInputs();
                // A semantic request answers from the build of its document's
                // current text, which a scheduled check of that document
                // produces, so the check runs first and is not canceled.
                if (handler.requires_check) {
                    if (requestDocumentUri(maybe_params)) |uri| {
                        if (self.scheduled_checks.getKey(uri)) |scheduled_uri| {
                            try self.checkScheduledDocument(scheduled_uri, .uncancelable);
                        }
                    }
                }
                try handler.call(self, id, maybe_params);
                return;
            }

            try self.sendError(id, .method_not_found, "method not implemented");
        }

        fn sendInvalidRequest(self: *Self, maybe_id: ?*protocol.JsonId) (Allocator.Error || error{WriteFailed})!void {
            try self.sendError(maybe_id, .invalid_request, "invalid request");
        }

        fn handleNotification(self: *Self, method: []const u8, params: ?std.json.Value) NotificationError!void {
            if (std.mem.eql(u8, method, "exit")) {
                self.state = if (self.state == .shutdown) .exit_success else .exit_failure;
                return;
            }

            switch (self.state) {
                .waiting_for_initialized => {
                    if (std.mem.eql(u8, method, "initialized")) {
                        self.state = .running;
                    }
                    return;
                },
                .running => {},
                .waiting_for_initialize, .shutdown, .exit_success, .exit_failure => return,
            }

            if (std.mem.eql(u8, method, "initialized")) return;
            if (notification_handlers.get(method)) |handler| {
                try handler(self, params);
                return;
            }

            // Other notifications are ignored until server capabilities are implemented.
        }

        pub fn sendNullResponse(self: *Self, id: *protocol.JsonId) (Allocator.Error || error{WriteFailed})!void {
            const Response = struct {
                jsonrpc: []const u8 = "2.0",
                id: protocol.JsonId,
                result: std.json.Value,
            };

            try self.transport.sendJson(Response{
                .id = id.*,
                .result = .{ .null = {} },
            });
        }

        pub fn sendError(self: *Self, id: ?*protocol.JsonId, code: protocol.ErrorCode, message: []const u8) (Allocator.Error || error{WriteFailed})!void {
            const Response = struct {
                jsonrpc: []const u8 = "2.0",
                id: ?protocol.JsonId,
                @"error": protocol.ResponseError,
            };

            try self.transport.sendJson(Response{
                .id = if (id) |value| value.* else null,
                .@"error" = .{ .code = code, .message = message },
            });
        }

        pub fn sendResponse(self: *Self, id: *protocol.JsonId, result: anytype) (Allocator.Error || error{WriteFailed})!void {
            const Response = struct {
                jsonrpc: []const u8 = "2.0",
                id: protocol.JsonId,
                result: @TypeOf(result),
            };

            try self.transport.sendJson(Response{
                .id = id.*,
                .result = result,
            });
        }

        pub fn onDocumentClosed(self: *Self, uri: []const u8) (Allocator.Error || error{WriteFailed})!void {
            self.unscheduleCheck(uri);
            self.doc_store.remove(uri);
            self.syntax_checker.closeDocument(uri);
            try self.syntax_checker.forget(uri);
            if (self.root_inputs.fetchRemove(uri)) |entry| {
                self.allocator.free(entry.key);
                self.freeRootInputs(entry.value);
                try self.installCoverage();
            }
            self.diagnostic_contributions.remove(self.allocator, uri);
            if (@hasDecl(SyntaxDriverType, "invalidateDocument")) try self.syntax_checker.invalidateDocument();
            try self.publishContributions(null);
        }

        /// The `textDocument.uri` a request names, if any.
        fn requestDocumentUri(maybe_params: ?std.json.Value) ?[]const u8 {
            const params = maybe_params orelse return null;
            if (params != .object) return null;
            const text_document = params.object.get("textDocument") orelse return null;
            if (text_document != .object) return null;
            const uri = text_document.object.get("uri") orelse return null;
            if (uri != .string) return null;
            return uri.string;
        }

        /// Schedule a check of the document, which runs once no message is
        /// pending, or before a semantic request about it.
        pub fn onDocumentChanged(self: *Self, uri: []const u8) Allocator.Error!void {
            if (self.scheduled_checks.contains(uri)) return;
            const owned = try self.allocator.dupe(u8, uri);
            errdefer self.allocator.free(owned);
            try self.scheduled_checks.put(self.allocator, owned, {});
        }

        /// Drop the document's scheduled check, if any.
        pub fn unscheduleCheck(self: *Self, uri: []const u8) void {
            const removed = self.scheduled_checks.fetchOrderedRemove(uri) orelse return;
            self.allocator.free(removed.key);
        }

        fn hasScheduledChecks(self: *const Self) bool {
            return self.state == .running and self.scheduled_checks.count() != 0;
        }

        /// Check the earliest scheduled document, canceling the check if a
        /// message that makes it stale arrives meanwhile.
        fn runScheduledCheck(self: *Self) (Allocator.Error || error{WriteFailed})!void {
            const uri = self.scheduled_checks.keys()[0];
            if (!self.inbox.beginCheck(uri)) return;
            try self.checkScheduledDocument(uri, .cancelable);
        }

        /// Check a scheduled document and publish its diagnostics. `uri` is
        /// the key in `scheduled_checks`, which stays scheduled only when the
        /// check is canceled: the message that canceled it has yet to be
        /// handled, and it schedules or drops the document again. A
        /// cancelable check is one `inbox.beginCheck` started.
        fn checkScheduledDocument(
            self: *Self,
            uri: []const u8,
            cancelation: enum { cancelable, uncancelable },
        ) (Allocator.Error || error{WriteFailed})!void {
            const cancel_request: ?*const std.atomic.Value(bool) = switch (cancelation) {
                .cancelable => &self.inbox.cancel_request,
                .uncancelable => null,
            };
            const result = self.runSyntaxCheck(uri, cancel_request);
            // The reader task stops reading `uri` before it is freed below.
            if (cancelation == .cancelable) self.inbox.endCheck();
            result catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.WriteFailed => return error.WriteFailed,
                error.Canceled => switch (cancelation) {
                    .cancelable => return,
                    .uncancelable => log.err("syntax check failed for {s}: {s}", .{ uri, @errorName(err) }),
                },
                else => log.err("syntax check failed for {s}: {s}", .{ uri, @errorName(err) }),
            };
            self.unscheduleCheck(uri);
            // Failed, skipped, and empty checks skip `installCoverage` inside
            // `runSyntaxCheck`, so flush any pending coverage change here.
            if (self.coverage_dirty) try self.installCoverage();
            if (self.test_hooks) |hooks| {
                if (hooks.reconcile_requested.load(.seq_cst) != hooks.reconcile_acknowledged.load(.seq_cst)) self.inbox.noteInputsChanged();
            }
        }

        fn runSyntaxCheck(self: *Self, uri: []const u8, cancel_request: ?*const std.atomic.Value(bool)) RunSyntaxCheckError!void {
            const doc = self.doc_store.get(uri);
            const root_path = if (self.client.root_uri) |root_uri|
                try uri_util.uriToPath(self.allocator, root_uri)
            else
                null;
            defer if (root_path) |p| self.allocator.free(p);
            if (comptime @hasField(SyntaxDriverType, "after_resolution")) {
                self.syntax_checker.after_resolution = if (self.test_hooks) |hooks| hooks.after_resolution else null;
            }
            const publish_sets = try self.syntax_checker.check(uri, if (doc) |d| d.text else null, root_path, cancel_request);
            if (self.test_hooks) |hooks| _ = hooks.checks.fetchAdd(1, .seq_cst);
            self.boundary(.after_check);
            var transferred = false;
            defer if (!transferred) Contributions.freeSets(self.allocator, publish_sets);
            // An empty list means the checker reused the previous result.
            if (publish_sets.len == 0) return;
            if (comptime @hasDecl(SyntaxDriverType, "takeCheckInputs")) {
                const taken_inputs = self.syntax_checker.takeCheckInputs();
                std.debug.assert(taken_inputs != null);
                try self.recordRootInputs(uri, taken_inputs orelse unreachable); // every check with non-empty `publish_sets` populates `check_inputs`
                // `root_inputs` already owns the recorded inputs if `installCoverage`
                // fails, leaving cleanup to `deinit` or a later replacement.
                try self.installCoverage();
            }
            for (publish_sets) |set| {
                if (!self.diagnostic_uris.contains(set.uri)) {
                    const key = try self.allocator.dupe(u8, set.uri);
                    errdefer self.allocator.free(key);
                    try self.diagnostic_uris.put(self.allocator, key, {});
                }
            }
            try self.diagnostic_contributions.replace(self.allocator, uri, publish_sets);
            transferred = true;
            try self.publishContributions(uri);
        }

        /// Store `taken` as `uri`'s consumed inputs, replacing any existing
        /// entry. Takes ownership of `taken` and frees it on allocation failure.
        fn recordRootInputs(self: *Self, uri: []const u8, taken: SyntaxDriverType.CheckInputs) Allocator.Error!void {
            errdefer taken.deinit(self.allocator);
            const entry = try self.root_inputs.getOrPut(self.allocator, uri);
            if (entry.found_existing) {
                self.freeRootInputs(entry.value_ptr.*);
            } else {
                entry.key_ptr.* = self.allocator.dupe(u8, uri) catch |err| {
                    self.root_inputs.removeByPtr(entry.key_ptr);
                    return err;
                };
            }
            entry.value_ptr.* = .{ .path = taken.target_path, .inputs = taken.inputs };
        }

        /// Report whether `uri` is open with an incomplete scheduled check
        /// other than `completed`.
        fn ownResultPending(self: *Self, uri: []const u8, completed: ?[]const u8) bool {
            if (self.doc_store.get(uri) == null) return false;
            if (completed) |done| if (std.mem.eql(u8, done, uri)) return false;
            return self.scheduled_checks.contains(uri);
        }

        /// Publish diagnostics for every tracked URI. Open documents receive
        /// only their own latest-buffer result. While an open document's check
        /// is pending, the server skips it rather than publishing other roots'
        /// saved-file reports or a prior buffer result.
        fn publishContributions(self: *Self, completed: ?[]const u8) (Allocator.Error || error{WriteFailed})!void {
            var retired: std.ArrayList([]const u8) = .empty;
            defer retired.deinit(self.allocator);
            // Do not mutate the map while its iterator is live. Even if a later
            // publication fails, retire URIs whose final clear already succeeded.
            defer for (retired.items) |uri| {
                const entry = self.diagnostic_uris.fetchRemove(uri).?;
                self.allocator.free(entry.key);
            };
            try retired.ensureTotalCapacity(self.allocator, self.diagnostic_uris.count());
            var uris = self.diagnostic_uris.keyIterator();
            while (uris.next()) |uri| {
                const open = self.doc_store.get(uri.*) != null;
                if (open and self.ownResultPending(uri.*, completed)) continue;
                var publish = try self.diagnostic_contributions.collect(self.allocator, uri.*, if (open) .open else .closed);
                defer publish.deinit(self.allocator);
                try self.publishDiagnostics(publish);
                if (self.doc_store.get(uri.*) == null and
                    !self.root_inputs.contains(uri.*) and
                    !self.diagnostic_contributions.referencesUri(uri.*))
                {
                    std.debug.assert(publish.diagnostics.len == 0);
                    retired.appendAssumeCapacity(uri.*);
                }
            }
        }

        fn publishDiagnostics(self: *Self, publish: Diagnostics.PublishDiagnostics) (Allocator.Error || error{WriteFailed})!void {
            const Notification = struct {
                jsonrpc: []const u8 = "2.0",
                method: []const u8 = "textDocument/publishDiagnostics",
                params: struct {
                    uri: []const u8,
                    diagnostics: []const Diagnostics.Diagnostic,
                },
            };

            self.logDebug("publishing {d} diagnostics for {s}", .{ publish.diagnostics.len, publish.uri });
            if (self.test_hooks) |hooks| _ = hooks.publications.fetchAdd(1, .seq_cst);

            try self.transport.sendJson(Notification{
                .params = .{ .uri = publish.uri, .diagnostics = publish.diagnostics },
            });
        }

        fn logDebug(self: *Self, comptime fmt: []const u8, args: anytype) void {
            if (!self.debug.server) return;
            var file = self.log_file orelse return;
            var buffer: [256]u8 = undefined;
            const msg = std.fmt.bufPrint(&buffer, fmt, args) catch return;
            file.writeStreamingAll(self.std_io, msg) catch return;
            file.writeStreamingAll(self.std_io, "\n") catch {};
            file.sync(self.std_io) catch {};
        }

        /// Returns the stored document (testing helper; returns null outside tests).
        pub fn getDocumentForTesting(self: *Self, uri: []const u8) ?DocumentStore.Document {
            if (!builtin.is_test) return null;
            return self.doc_store.get(uri);
        }
    };
}

/// Launches the LSP server wired to stdin/stdout, optionally mirroring traffic to disk.
pub fn runWithStdIo(allocator: std.mem.Allocator, std_io: std.Io, roc_ctx: CoreCtx, debug: DebugOptions) RunWithStdIoError!void {
    var stdin_file = std.Io.File.stdin();
    var stdout_file = std.Io.File.stdout();

    var stdin_buffer: [4096]u8 = undefined;
    var stdout_buffer: [4096]u8 = undefined;
    const reader = stdin_file.readerStreaming(std_io, &stdin_buffer);
    const writer = stdout_file.writerStreaming(std_io, &stdout_buffer);

    var log_file: ?std.Io.File = null;
    const enable_logging = debug.transport or debug.build or debug.syntax or debug.server;
    if (enable_logging) {
        const log_info = try createLogFile(allocator, std_io, roc_ctx);
        log_file = log_info.file;
        const stderr_file = std.Io.File.stderr();
        stderr_file.writeStreamingAll(std_io, "roc-lsp logging to ") catch {};
        stderr_file.writeStreamingAll(std_io, log_info.path) catch {};
        stderr_file.writeStreamingAll(std_io, "\n") catch {};
        allocator.free(log_info.path);
        const divider = "\n===== roc-lsp session start =====\n";
        log_file.?.writeStreamingAll(std_io, divider) catch {};
        log_file.?.writeStreamingAll(std_io, "\n") catch {};
        log_file.?.sync(std_io) catch {};
    }

    const StdServer = Server(@TypeOf(reader), @TypeOf(writer));
    var server = try StdServer.init(allocator, std_io, reader, writer, log_file, debug);
    defer server.deinit();
    try server.run();

    if (log_file) |file| {
        if (!debug.transport) {
            file.close(std_io);
        }
    }
}

const LogFileInfo = struct {
    file: std.Io.File,
    path: []u8,
};

/// Create a private log for this session. Never reopen an existing path.
fn createLogFile(allocator: std.mem.Allocator, std_io: std.Io, roc_ctx: CoreCtx) CreateLogFileError!LogFileInfo {
    const cache_config = CacheConfig{ .roc_ctx = roc_ctx };
    const dir_path = try cache_config.getEffectiveCacheDir(allocator);
    defer allocator.free(dir_path);
    try std.Io.Dir.cwd().createDirPath(std_io, dir_path);
    var nonce: [16]u8 = undefined;
    std_io.random(&nonce);
    const filename = try std.fmt.allocPrint(allocator, "lsp-debug-{x}.log", .{nonce});
    defer allocator.free(filename);
    const absolute_path = try std.fs.path.resolve(allocator, &.{ dir_path, filename });
    errdefer allocator.free(absolute_path);
    const file = try createPrivateLog(std_io, absolute_path);
    return .{ .file = file, .path = absolute_path };
}

fn createPrivateLog(std_io: std.Io, absolute_path: []const u8) std.Io.File.OpenError!std.Io.File {
    return std.Io.Dir.createFileAbsolute(std_io, absolute_path, .{
        .exclusive = true,
        .permissions = if (builtin.os.tag == .windows) .default_file else .fromMode(0o600),
    });
}

test "diagnostic URIs retire after the last successful clear and are not republished" {
    const a = std.testing.allocator;
    const Writer = struct {
        output: *std.ArrayList(u8),
        fail: *bool,

        pub fn writeAll(self: *@This(), bytes: []const u8) error{ OutOfMemory, WriteFailed }!void {
            if (self.fail.*) return error.WriteFailed;
            try self.output.appendSlice(std.testing.allocator, bytes);
        }
    };
    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(a);
    var fail = false;
    const TestServer = ServerWithSyntaxDriver(void, Writer, struct {
        pub fn init(_: Allocator, _: std.Io, _: DebugFlags, _: ?std.Io.File) @This() {
            return .{};
        }
        pub fn deinit(_: *@This()) void {}
    });
    var server = try TestServer.init(a, std.testing.io, {}, .{ .output = &output, .fail = &fail }, null, .{});
    defer server.deinit();
    const uri = "file:///dependency.roc";
    try server.diagnostic_uris.put(a, try a.dupe(u8, uri), {});
    for ([_][]const u8{ "first", "second" }) |root| {
        const sets = try a.alloc(Diagnostics.PublishDiagnostics, 1);
        sets[0] = .{ .uri = try a.dupe(u8, uri), .diagnostics = try a.alloc(Diagnostics.Diagnostic, 0) };
        try server.diagnostic_contributions.replace(a, root, sets);
    }
    server.diagnostic_contributions.remove(a, "first");
    try server.publishContributions(null);
    try std.testing.expect(server.diagnostic_uris.contains(uri));
    server.diagnostic_contributions.remove(a, "second");
    try server.doc_store.upsert(uri, 1, "");
    try server.publishContributions(null);
    try std.testing.expect(server.diagnostic_uris.contains(uri));
    server.doc_store.remove(uri);
    fail = true;
    try std.testing.expectError(error.WriteFailed, server.publishContributions(null));
    try std.testing.expect(server.diagnostic_uris.contains(uri));
    fail = false;
    output.clearRetainingCapacity();
    try server.publishContributions(null);
    try std.testing.expect(!server.diagnostic_uris.contains(uri));
    try std.testing.expect(std.mem.find(u8, output.items, uri) != null);
    try std.testing.expect(std.mem.find(u8, output.items, "\"diagnostics\":[]") != null);
    output.clearRetainingCapacity();
    try server.publishContributions(null);
    try std.testing.expectEqual(@as(usize, 0), output.items.len);
}

fn TestWatchServer(comptime Writer: type) type {
    return ServerWithSyntaxDriver(void, Writer, struct {
        pub fn init(_: Allocator, _: std.Io, _: DebugFlags, _: ?std.Io.File) @This() {
            return .{};
        }
        pub fn deinit(_: *@This()) void {}
        pub fn closeDocument(_: *@This(), _: []const u8) void {}
        pub fn forget(_: *@This(), _: []const u8) Allocator.Error!void {}
    });
}

const DiscardWriter = struct {
    pub fn writeAll(_: *@This(), _: []const u8) error{WriteFailed}!void {}
};

test "ROC-12252 refreshInputs frees changed-root URI when allocation fails" {
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const io = std.testing.io;
    try tmp.dir.writeFile(io, .{ .sub_path = "input.txt", .data = "changed" });
    const dir = try tmp.dir.realPathFileAlloc(io, ".", std.testing.allocator);
    defer std.testing.allocator.free(dir);
    const input_path = try std.fs.path.join(std.testing.allocator, &.{ dir, "input.txt" });
    defer std.testing.allocator.free(input_path);
    const Run = struct {
        fn run(allocator: Allocator, path: []const u8) (Allocator.Error || error{WriteFailed})!void {
            var server = try TestWatchServer(DiscardWriter).init(allocator, std.testing.io, {}, .{}, null, .{});
            defer server.deinit();
            server.state = .running;
            // Disable watcher registration so `refreshInputs` runs comparison only.
            server.watch_failed = true;
            const inputs = try allocator.alloc(compile.watch_inputs.Input, 1);
            inputs[0] = .{ .path = allocator.dupe(u8, path) catch |err| {
                allocator.free(inputs);
                return err;
            }, .state = .missing };
            const target = allocator.dupeSentinel(u8, "/target.roc", 0) catch |err| {
                compile.watch_inputs.deinit(allocator, inputs);
                return err;
            };
            const key = allocator.dupe(u8, "file:///target.roc") catch |err| {
                allocator.free(target);
                compile.watch_inputs.deinit(allocator, inputs);
                return err;
            };
            server.root_inputs.put(allocator, key, .{ .path = target, .inputs = inputs }) catch |err| {
                allocator.free(key);
                allocator.free(target);
                compile.watch_inputs.deinit(allocator, inputs);
                return err;
            };
            try server.refreshInputs();
        }
    };
    try std.testing.checkAllAllocationFailures(std.testing.allocator, Run.run, .{input_path});
}

test "ROC-12252 open URI ignores saved-file reports from other roots" {
    const a = std.testing.allocator;
    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(a);
    const Writer = struct {
        output: *std.ArrayList(u8),
        pub fn writeAll(self: *@This(), bytes: []const u8) error{ OutOfMemory, WriteFailed }!void {
            try self.output.appendSlice(std.testing.allocator, bytes);
        }
    };
    var server = try TestWatchServer(Writer).init(a, std.testing.io, {}, .{ .output = &output }, null, .{});
    defer server.deinit();
    const dep = "file:///dependency.roc";
    try server.diagnostic_uris.put(a, try a.dupe(u8, dep), {});
    const sets = try a.alloc(Diagnostics.PublishDiagnostics, 1);
    sets[0] = .{ .uri = try a.dupe(u8, dep), .diagnostics = try a.alloc(Diagnostics.Diagnostic, 1) };
    sets[0].diagnostics[0] = .{ .range = .{ .start = .{ .line = 0, .character = 0 }, .end = .{ .line = 0, .character = 1 } }, .message = try a.dupe(u8, "saved") };
    try server.diagnostic_contributions.replace(a, "file:///importer.roc", sets);
    // Skip publication while the open document's check is pending.
    try server.doc_store.upsert(dep, 1, "");
    try server.onDocumentChanged(dep);
    try server.publishContributions("file:///importer.roc");
    try std.testing.expect(std.mem.find(u8, output.items, dep) == null);
    // Without its own contribution, an open document publishes an empty set.
    server.unscheduleCheck(dep);
    try server.publishContributions(null);
    try std.testing.expect(std.mem.find(u8, output.items, "saved") == null);
    try std.testing.expect(std.mem.find(u8, output.items, "\"diagnostics\":[]") != null);
    // Closing the document exposes the importer's saved-file report.
    server.doc_store.remove(dep);
    output.clearRetainingCapacity();
    try server.publishContributions(null);
    try std.testing.expect(std.mem.find(u8, output.items, "saved") != null);
}

test "ROC-12252 pending coverage change survives an empty check" {
    const a = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "input.txt", .data = "ok" });
    const dir = try tmp.dir.realPathFileAlloc(io, ".", a);
    defer a.free(dir);
    const input_path = try std.fs.path.join(a, &.{ dir, "input.txt" });
    defer a.free(input_path);
    const SkippingDriver = struct {
        pub const CheckError = Allocator.Error || error{ Canceled, AccessDenied };
        pub fn init(_: Allocator, _: std.Io, _: DebugFlags, _: ?std.Io.File) @This() {
            return .{};
        }
        pub fn deinit(_: *@This()) void {}
        pub fn closeDocument(_: *@This(), _: []const u8) void {}
        pub fn forget(_: *@This(), _: []const u8) Allocator.Error!void {}
        /// Simulate an unchanged-text check that reuses its prior result.
        pub fn check(_: *@This(), _: []const u8, _: ?[]const u8, _: ?[]const u8, _: ?*const std.atomic.Value(bool)) CheckError![]Diagnostics.PublishDiagnostics {
            return &.{};
        }
    };
    var server = try ServerWithSyntaxDriver(void, DiscardWriter, SkippingDriver).init(a, io, {}, .{}, null, .{});
    defer server.deinit();
    server.state = .running;
    const uri = "file:///target.roc";
    const inputs = try a.alloc(compile.watch_inputs.Input, 1);
    inputs[0] = .{ .path = try a.dupe(u8, input_path), .state = .{ .hash = base.SourceDigest.of("ok").bytes } };
    try server.root_inputs.put(a, try a.dupe(u8, uri), .{ .path = try a.dupeSentinel(u8, "/target.roc", 0), .inputs = inputs });
    // Simulate a pending coverage change deferred to a scheduled check.
    server.coverage_dirty = true;
    try server.doc_store.upsert(uri, 1, "");
    try server.onDocumentChanged(uri);
    try server.checkScheduledDocument(server.scheduled_checks.keys()[0], .uncancelable);
    try std.testing.expect(server.watcher != null);
    try std.testing.expect(!server.coverage_dirty);
}

/// Test driver that returns one empty diagnostic set and one `CheckInputs`
/// value per check so `runSyntaxCheck` populates `root_inputs`.
const RecordingDriver = struct {
    allocator: Allocator,
    pending: ?CheckInputs = null,
    pub const CheckError = Allocator.Error || error{ Canceled, AccessDenied };
    pub const CheckInputs = struct {
        target_path: [:0]const u8,
        inputs: []const compile.watch_inputs.Input,
        pub fn deinit(self: CheckInputs, allocator: Allocator) void {
            allocator.free(self.target_path);
            compile.watch_inputs.deinit(allocator, self.inputs);
        }
    };
    pub fn init(allocator: Allocator, _: std.Io, _: DebugFlags, _: ?std.Io.File) @This() {
        return .{ .allocator = allocator };
    }
    pub fn deinit(self: *@This()) void {
        if (self.pending) |taken| taken.deinit(self.allocator);
    }
    pub fn closeDocument(_: *@This(), _: []const u8) void {}
    pub fn forget(_: *@This(), _: []const u8) Allocator.Error!void {}
    pub fn check(self: *@This(), uri: []const u8, _: ?[]const u8, _: ?[]const u8, _: ?*const std.atomic.Value(bool)) CheckError![]Diagnostics.PublishDiagnostics {
        const inputs = try self.allocator.alloc(compile.watch_inputs.Input, 1);
        inputs[0] = .{ .path = self.allocator.dupe(u8, "/watched/input.txt") catch |err| {
            self.allocator.free(inputs);
            return err;
        }, .state = .missing };
        const target = self.allocator.dupeSentinel(u8, "/watched/target.roc", 0) catch |err| {
            compile.watch_inputs.deinit(self.allocator, inputs);
            return err;
        };
        if (self.pending) |old| old.deinit(self.allocator);
        self.pending = .{ .target_path = target, .inputs = inputs };
        const sets = try self.allocator.alloc(Diagnostics.PublishDiagnostics, 1);
        errdefer self.allocator.free(sets);
        sets[0] = .{ .uri = try self.allocator.dupe(u8, uri), .diagnostics = &.{} };
        return sets;
    }
    pub fn takeCheckInputs(self: *@This()) ?CheckInputs {
        const taken = self.pending;
        self.pending = null;
        return taken;
    }
};

const FailingTransportWriter = struct {
    fail: bool,
    pub fn writeAll(self: *@This(), _: []const u8) error{WriteFailed}!void {
        if (self.fail) return error.WriteFailed;
    }
};

const RecordingServer = ServerWithSyntaxDriver(void, FailingTransportWriter, RecordingDriver);

/// Run `runSyntaxCheck` with startup coverage failing, optionally seeding
/// a prior `root_inputs` entry first, and tear down the server.
fn checkWithFailingCoverage(allocator: Allocator, existing: bool, fail_transport: bool) (Allocator.Error || error{ WriteFailed, Canceled, AccessDenied })!void {
    var hooks: TestHooks = .{};
    hooks.fail_startup.store(true, .seq_cst);
    var server = try RecordingServer.init(allocator, std.testing.io, {}, .{ .fail = fail_transport }, null, .{});
    defer server.deinit();
    server.state = .running;
    server.test_hooks = &hooks;
    const uri = "file:///watched/target.roc";
    if (existing) {
        // Seed an existing entry so `recordRootInputs` exercises replacement.
        Contributions.freeSets(allocator, try server.syntax_checker.check(uri, null, null, null));
        try server.recordRootInputs(uri, server.syntax_checker.takeCheckInputs().?);
    }
    try server.runSyntaxCheck(uri, null);
}

test "ROC-12252 root_inputs retains single ownership when installCoverage fails" {
    for ([_]bool{ false, true }) |existing| {
        // Fail `reportWatchFailure` with `error.WriteFailed` after input transfer.
        try std.testing.expectError(error.WriteFailed, checkWithFailingCoverage(std.testing.allocator, existing, true));
        // Exercise every allocation failure across recording, coverage, and teardown.
        try std.testing.checkAllAllocationFailures(std.testing.allocator, checkWithFailingCoverage, .{ existing, false });
    }
}

test "debug log refuses existing files and symlinks and has private permissions" {
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const io = std.testing.io;
    const dir = try tmp.dir.realPathFileAlloc(io, ".", std.testing.allocator);
    defer std.testing.allocator.free(dir);
    const path = try std.fs.path.join(std.testing.allocator, &.{ dir, "log" });
    defer std.testing.allocator.free(path);
    const file = try createPrivateLog(io, path);
    defer file.close(io);
    try file.writeStreamingAll(io, "original");
    try std.testing.expectError(error.PathAlreadyExists, createPrivateLog(io, path));
    // The log handle only writes, and Windows grants a write-only handle no
    // right to read the file's attributes, so the file is examined by path.
    const stat = try tmp.dir.statFile(io, "log", .{});
    try std.testing.expectEqual(@as(u64, 8), stat.size);
    if (builtin.os.tag != .windows) {
        try std.testing.expectEqual(@as(std.posix.mode_t, 0o600), stat.permissions.toMode() & 0o777);
        const link = try std.fs.path.join(std.testing.allocator, &.{ dir, "link" });
        defer std.testing.allocator.free(link);
        try tmp.dir.symLink(io, "log", "link", .{});
        try std.testing.expectError(error.PathAlreadyExists, createPrivateLog(io, link));
    }
}

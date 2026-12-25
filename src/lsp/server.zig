//! LSP server implementation that routes requests and notifications to handlers.

const std = @import("std");
const Allocator = std.mem.Allocator;
const builtin = @import("builtin");
const CacheConfig = @import("compile").CacheConfig;
const CoreCtx = @import("ctx").CoreCtx;
const protocol = @import("protocol.zig");
const makeTransport = @import("transport.zig").Transport;
const DocumentStore = @import("document_store.zig").DocumentStore;
const DebugFlags = @import("debug.zig").DebugFlags;
const Diagnostics = @import("diagnostics.zig");
const uri_util = @import("uri.zig");
const inbox_mod = @import("inbox.zig");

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
pub const CreateLogFileError = Allocator.Error || std.Io.File.OpenError || std.Io.Dir.CreateDirPathError || error{NoHomeDirectory};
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
        inbox: InboxType,
        /// Open documents whose text changed since they were last checked, in
        /// the order they changed. Owns its keys.
        scheduled_checks: std.StringArrayHashMapUnmanaged(void) = .empty,
        log_file: ?std.Io.File = null,
        debug: DebugFlags,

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
            return .{
                .allocator = allocator,
                .std_io = std_io,
                .transport = TransportType.init(allocator, std_io, reader, writer, if (debug_options.transport) log_file else null),
                .doc_store = DocumentStore.init(allocator),
                .syntax_checker = SyntaxDriverType.init(allocator, std_io, flags, log_file),
                .inbox = InboxType.init(allocator, std_io),
                .log_file = log_file,
                .debug = flags,
            };
        }

        pub fn deinit(self: *Self) void {
            self.client.deinit(self.allocator);
            self.transport.deinit();
            self.doc_store.deinit();
            self.syntax_checker.deinit();
            self.inbox.deinit();
            for (self.scheduled_checks.keys()) |uri| self.allocator.free(uri);
            self.scheduled_checks.deinit(self.allocator);
        }

        /// Serve until the client exits or its input ends. A reader task
        /// receives messages while this task handles them and checks
        /// documents, so an edit that arrives during a check cancels that
        /// check when it makes the check stale.
        pub fn run(self: *Self) RunError!void {
            var reader = try std.Io.concurrent(self.std_io, readMessages, .{self});
            defer reader.cancel(self.std_io);

            while (self.state != .exit_success and self.state != .exit_failure) {
                switch (self.inbox.next(self.hasScheduledChecks())) {
                    .message => |message| {
                        var owned = message;
                        defer owned.deinit(self.allocator);
                        try self.handleMessage(&owned);
                    },
                    .idle => try self.runScheduledCheck(),
                    .ended => |maybe_err| {
                        if (maybe_err) |err| return err;
                        // No input can make the remaining checks stale.
                        while (self.hasScheduledChecks()) {
                            const uri = self.scheduled_checks.keys()[0];
                            try self.checkScheduledDocument(uri, .uncancelable);
                        }
                        return;
                    },
                }
            }
        }

        /// The reader task: receive messages until the input ends or the
        /// server cancels this task.
        fn readMessages(self: *Self) void {
            while (true) {
                if (!self.transport.hasBufferedInput()) self.inbox.noteWaiting();
                const payload = self.transport.readMessage() catch |err| switch (err) {
                    error.EndOfStream => return self.inbox.finish(null),
                    error.HeaderTooLong,
                    error.InvalidHeader,
                    error.MissingContentLength,
                    error.OutOfMemory,
                    error.PayloadTooLarge,
                    => return self.inbox.finish(err),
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

        /// Ask the client to show the user a warning.
        pub fn showWarning(self: *Self, message: []const u8) (Allocator.Error || error{WriteFailed})!void {
            const Notification = struct {
                jsonrpc: []const u8 = "2.0",
                method: []const u8 = "window/showMessage",
                params: struct {
                    /// `MessageType.Warning` in the LSP specification.
                    type: u8 = 2,
                    message: []const u8,
                },
            };

            try self.transport.sendJson(Notification{ .params = .{ .message = message } });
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
        }

        fn runSyntaxCheck(self: *Self, uri: []const u8, cancel_request: ?*const std.atomic.Value(bool)) RunSyntaxCheckError!void {
            const doc = self.doc_store.get(uri);
            const root_path = if (self.client.root_uri) |root_uri|
                try uri_util.uriToPath(self.allocator, root_uri)
            else
                null;
            defer if (root_path) |p| self.allocator.free(p);
            const publish_sets = try self.syntax_checker.check(uri, if (doc) |d| d.text else null, root_path, cancel_request);
            defer {
                for (publish_sets) |*set| set.deinit(self.allocator);
                self.allocator.free(publish_sets);
            }

            for (publish_sets) |set| {
                try self.publishDiagnostics(set);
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

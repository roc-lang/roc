//! Handler for the LSP `initialize` request that sets up the server-client connection.

const std = @import("std");
const Allocator = std.mem.Allocator;
const protocol = @import("../protocol.zig");
const capabilities = @import("../capabilities.zig");
const uri_util = @import("../uri.zig");
const MainFiles = @import("../main_files.zig").MainFiles;

/// Returns the `initialize` method handler for the LSP.
pub fn handler(comptime ServerType: type) type {
    return struct {
        pub fn call(self: *ServerType, id: *protocol.JsonId, maybe_params: ?std.json.Value) (Allocator.Error || error{WriteFailed})!void {
            if (self.state != .waiting_for_initialize) {
                try ServerType.sendError(self, id, .invalid_request, "server was already initialized");
                return;
            }

            const params_value = maybe_params orelse return try ServerType.sendError(self, id, .invalid_params, "initialize requires params");

            var params = protocol.InitializeParams.fromJson(self.allocator, params_value) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.InvalidParams => {
                    try ServerType.sendError(self, id, .invalid_params, "invalid initialize params");
                    return;
                },
            };
            defer params.deinit(self.allocator);

            const response = protocol.InitializeResult{
                .capabilities = capabilities.buildCapabilities(),
                .serverInfo = .{
                    .name = ServerType.server_name,
                    .version = ServerType.version,
                },
            };

            try ServerType.sendResponse(self, id, response);

            self.client.deinit(self.allocator);
            params.moveInto(&self.client);
            self.state = .waiting_for_initialized;

            try selectMainFiles(self, params_value);
        }

        /// Give the checker the main files the client listed, and show the
        /// user what is wrong with the entries that name none.
        fn selectMainFiles(self: *ServerType, params_value: std.json.Value) (Allocator.Error || error{WriteFailed})!void {
            const workspace_root = if (self.client.root_uri) |root_uri|
                uri_util.uriToPath(self.allocator, root_uri) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.InvalidUri => null,
                }
            else
                null;
            defer if (workspace_root) |root| self.allocator.free(root);

            const main_files = try MainFiles.fromInitializeParams(self.allocator, self.std_io, params_value, workspace_root);
            defer main_files.deinit(self.allocator);
            try self.syntax_checker.setMainFiles(main_files.paths);
            for (main_files.warnings) |warning| try ServerType.showWarning(self, warning);
        }
    };
}

//! The `mainFiles` initialization option: the main files of a workspace that
//! are not named `main.roc`, as paths relative to the workspace folder.
//!
//! A listed file is the main file of its own folder, so it owns the modules
//! in that folder and in every folder below it that has no nearer main file
//! (`BuildEnv.workspace_main_files`).

const std = @import("std");
const Allocator = std.mem.Allocator;

/// The main files a client listed, and what to tell the user about the
/// entries that name none.
pub const MainFiles = struct {
    /// The usable entries as absolute paths, no two in the same folder. The
    /// folder is resolved the same way as a checked file's own path, and the
    /// file name is kept as written.
    paths: []const []const u8,
    /// One message for each problem with the option.
    warnings: []const []const u8,

    /// Read the option from the `initialize` request's params. An entry with a
    /// problem is left out of `paths` and has a warning. Without a workspace
    /// folder a relative path names nothing, so it is left out.
    pub fn fromInitializeParams(
        allocator: Allocator,
        std_io: std.Io,
        params: std.json.Value,
        workspace_root: ?[]const u8,
    ) Allocator.Error!MainFiles {
        var builder: Builder = .{ .allocator = allocator, .std_io = std_io, .workspace_root = workspace_root };
        defer builder.deinit();

        if (optionValue(params)) |value| switch (value) {
            .null => {},
            .array => |entries| for (entries.items) |entry| switch (entry) {
                .string => |written| try builder.add(written),
                .null, .bool, .integer, .float, .number_string, .array, .object => builder.malformed = true,
            },
            .bool, .integer, .float, .number_string, .string, .object => builder.malformed = true,
        };
        if (builder.malformed) try builder.warn("mainFiles must be a list of paths to .roc files.", .{});

        const paths = try builder.paths.toOwnedSlice(allocator);
        errdefer freeStrings(allocator, paths);
        return .{ .paths = paths, .warnings = try builder.warnings.toOwnedSlice(allocator) };
    }

    pub fn deinit(self: MainFiles, allocator: Allocator) void {
        freeStrings(allocator, self.paths);
        freeStrings(allocator, self.warnings);
    }
};

/// Free a slice of owned strings.
pub fn freeStrings(allocator: Allocator, strings: []const []const u8) void {
    for (strings) |string| allocator.free(string);
    allocator.free(strings);
}

fn optionValue(params: std.json.Value) ?std.json.Value {
    if (params != .object) return null;
    const options = params.object.get("initializationOptions") orelse return null;
    if (options != .object) return null;
    return options.object.get("mainFiles");
}

const Builder = struct {
    allocator: Allocator,
    std_io: std.Io,
    workspace_root: ?[]const u8,
    paths: std.ArrayList([]const u8) = .empty,
    /// The entry each of `paths` came from, borrowed from the request.
    written: std.ArrayList([]const u8) = .empty,
    warnings: std.ArrayList([]const u8) = .empty,
    /// Whether the option or one of its entries is not of the form it takes.
    malformed: bool = false,

    fn deinit(self: *Builder) void {
        for (self.paths.items) |path| self.allocator.free(path);
        self.paths.deinit(self.allocator);
        self.written.deinit(self.allocator);
        for (self.warnings.items) |warning| self.allocator.free(warning);
        self.warnings.deinit(self.allocator);
    }

    fn warn(self: *Builder, comptime fmt: []const u8, args: anytype) Allocator.Error!void {
        const message = try std.fmt.allocPrint(self.allocator, fmt, args);
        errdefer self.allocator.free(message);
        try self.warnings.append(self.allocator, message);
    }

    fn add(self: *Builder, written: []const u8) Allocator.Error!void {
        if (!std.mem.eql(u8, std.fs.path.extension(written), ".roc")) {
            self.malformed = true;
            return;
        }
        const path = switch (try self.locate(written)) {
            .file => |path| path,
            .missing => return self.warn("mainFiles: {s} does not exist.", .{written}),
            .directory => {
                self.malformed = true;
                return;
            },
            .no_workspace => return,
        };
        errdefer self.allocator.free(path);

        const folder = std.fs.path.dirname(path);
        for (self.paths.items, self.written.items) |other, other_written| {
            if (!std.mem.eql(u8, std.fs.path.dirname(other) orelse "", folder orelse "")) continue;
            try self.warn("mainFiles: {s} and {s} are in the same folder. List only one of them.", .{ other_written, written });
            self.allocator.free(path);
            return;
        }

        try self.paths.ensureUnusedCapacity(self.allocator, 1);
        try self.written.append(self.allocator, written);
        self.paths.appendAssumeCapacity(path);
    }

    const Location = union(enum) {
        /// An owned absolute path.
        file: []const u8,
        missing,
        directory,
        no_workspace,
    };

    /// A file that is there but cannot be examined is still the main file its
    /// entry names: checking a module it owns reports why it cannot be read.
    fn locate(self: *Builder, written: []const u8) Allocator.Error!Location {
        const allocator = self.allocator;
        const lexical = if (std.fs.path.isAbsolute(written))
            try std.fs.path.resolve(allocator, &.{written})
        else
            try std.fs.path.resolve(allocator, &.{ self.workspace_root orelse return .no_workspace, written });
        defer allocator.free(lexical);

        const lexical_folder = std.fs.path.dirname(lexical) orelse return .directory;
        const cwd = std.Io.Dir.cwd();
        const folder = cwd.realPathFileAlloc(self.std_io, lexical_folder, allocator) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.FileNotFound, error.NotDir => return .missing,
            else => try allocator.dupeSentinel(u8, lexical_folder, 0),
        };
        defer allocator.free(folder);

        const path = try std.fs.path.join(allocator, &.{ folder, std.fs.path.basename(lexical) });
        errdefer allocator.free(path);
        const kind = if (cwd.statFile(self.std_io, path, .{})) |stat| stat.kind else |err| switch (err) {
            error.FileNotFound, error.NotDir => {
                allocator.free(path);
                return .missing;
            },
            else => return .{ .file = path },
        };
        if (kind == .directory) {
            allocator.free(path);
            return .directory;
        }
        return .{ .file = path };
    }
};

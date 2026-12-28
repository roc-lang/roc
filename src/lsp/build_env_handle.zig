//! Reference-counted wrapper for BuildEnv used by the LSP.
//!
//! This is a small ownership layer that ensures a BuildEnv is only deinitialized
//! once all logical owners (the syntax checker's current build and any request
//! still reading it) have released it. Debug tracking records who
//! retains/releases to catch mismatches.

const std = @import("std");
const compile = @import("compile");
const can = @import("can");
const scope_map = @import("scope_map.zig");
const source_symbols = @import("source_symbols.zig");
const TypeNames = @import("type_names.zig").TypeNames;

const Allocator = std.mem.Allocator;
const BuildEnv = compile.BuildEnv;
const ModuleEnv = can.ModuleEnv;

/// Reference-counted owner for a `BuildEnv` shared across LSP components.
pub const BuildEnvHandle = struct {
    allocator: Allocator,
    env: BuildEnv,
    cwd: [:0]const u8,
    ref_count: usize = 0,
    debug: bool = false,
    owners: std.StringHashMapUnmanaged(usize) = .{},
    document_path: ?[]const u8 = null,
    document_hash: ?[32]u8 = null,
    /// The errors checking reported in the source document.
    document_errors: []const source_symbols.ErrorSite = &.{},
    /// Scope maps of this env's modules, built on first request. A module's
    /// CIR does not change once its build env holds it, so each map stays
    /// valid until the env is freed.
    scope_maps: std.ArrayList(ScopeMapEntry) = .empty,
    /// Refactoring indexes are LSP-only and allocated on the first query.
    symbol_indexes: std.ArrayList(source_symbols.Index) = .empty,
    /// How this env's documents name types, built on first request.
    type_names: std.ArrayList(*TypeNames) = .empty,

    const ScopeMapEntry = struct {
        module_env: *const ModuleEnv,
        scope_map: scope_map.ScopeMap,
    };

    /// Create a new handle with a single owner.
    pub fn create(allocator: Allocator, env: BuildEnv, cwd: [:0]const u8, owner: []const u8, debug: bool) Allocator.Error!*BuildEnvHandle {
        const handle = try allocator.create(BuildEnvHandle);
        handle.* = .{
            .allocator = allocator,
            .env = env,
            .cwd = cwd,
            .ref_count = 1,
            .debug = debug,
        };
        if (debug) {
            handle.addOwner(owner);
            handle.log("create", owner);
        }
        return handle;
    }

    /// Get a stable pointer to the underlying BuildEnv.
    pub fn envPtr(self: *BuildEnvHandle) *BuildEnv {
        return &self.env;
    }

    /// Record the source document used for this build environment.
    pub fn setDocumentContent(self: *BuildEnvHandle, path: []const u8, hash: [32]u8) Allocator.Error!void {
        const owned_path = try self.allocator.dupe(u8, path);
        if (self.document_path) |old_path| {
            self.allocator.free(old_path);
        }
        self.document_path = owned_path;
        self.document_hash = hash;
    }

    pub fn matchesDocumentContent(self: *const BuildEnvHandle, path: []const u8, hash: [32]u8) bool {
        const stored_path = self.document_path orelse return false;
        const stored_hash = self.document_hash orelse return false;
        return std.mem.eql(u8, stored_path, path) and std.mem.eql(u8, &stored_hash, &hash);
    }

    /// Record the errors reported in the source document. Takes ownership of
    /// `errors`, which this handle's allocator allocated.
    pub fn setDocumentErrors(self: *BuildEnvHandle, errors: []const source_symbols.ErrorSite) void {
        self.allocator.free(self.document_errors);
        self.document_errors = errors;
    }

    /// The scope bindings of `module_env`, which must be a module of this
    /// handle's env. The slice stays valid until the handle is freed.
    pub fn scopeBindings(self: *BuildEnvHandle, module_env: *ModuleEnv) Allocator.Error![]const scope_map.Binding {
        for (self.scope_maps.items) |entry| {
            if (entry.module_env == module_env) return entry.scope_map.bindings.items;
        }

        try self.scope_maps.ensureUnusedCapacity(self.allocator, 1);
        var built = scope_map.ScopeMap.init(self.allocator);
        errdefer built.deinit();
        try built.build(module_env);
        self.scope_maps.appendAssumeCapacity(.{ .module_env = module_env, .scope_map = built });
        return built.bindings.items;
    }

    pub fn sourceSymbols(self: *BuildEnvHandle, module_env: *ModuleEnv, resolve_method: source_symbols.ResolveMethod) Allocator.Error!*const source_symbols.Index {
        for (self.symbol_indexes.items) |*index| {
            if (index.env == module_env) return index;
        }
        var index = try source_symbols.Index.init(self.allocator, module_env, resolve_method);
        errdefer index.deinit();
        try self.symbol_indexes.append(self.allocator, index);
        return &self.symbol_indexes.items[self.symbol_indexes.items.len - 1];
    }

    /// How the document at `document_path`, checked as `module_env`, names
    /// types. The result stays valid until the handle is freed.
    pub fn typeNames(self: *BuildEnvHandle, module_env: *ModuleEnv, document_path: []const u8) Allocator.Error!*TypeNames {
        for (self.type_names.items) |names| {
            if (names.env == module_env) return names;
        }
        try self.type_names.ensureUnusedCapacity(self.allocator, 1);
        const names = try TypeNames.create(self.allocator, self.envPtr(), module_env, document_path);
        self.type_names.appendAssumeCapacity(names);
        return names;
    }

    /// Retain the handle for an additional owner.
    pub fn retain(self: *BuildEnvHandle, owner: []const u8) void {
        self.ref_count += 1;
        if (self.debug) {
            self.addOwner(owner);
            self.log("retain", owner);
        }
    }

    /// Release the handle for a given owner.
    /// When ref_count reaches zero, the BuildEnv is deinitialized and freed.
    pub fn release(self: *BuildEnvHandle, owner: []const u8) void {
        std.debug.assert(self.ref_count > 0);
        if (self.debug) {
            self.removeOwner(owner);
            self.log("release", owner);
        }

        self.ref_count -= 1;
        if (self.ref_count == 0) {
            if (self.debug) {
                // In debug mode, all owner counts should be fully released.
                std.debug.assert(self.owners.count() == 0);
            }
            if (self.document_path) |path| {
                self.allocator.free(path);
            }
            self.allocator.free(self.document_errors);
            self.owners.deinit(self.allocator);
            for (self.scope_maps.items) |*entry| entry.scope_map.deinit();
            self.scope_maps.deinit(self.allocator);
            for (self.symbol_indexes.items) |*index| index.deinit();
            self.symbol_indexes.deinit(self.allocator);
            for (self.type_names.items) |names| names.destroy(self.allocator);
            self.type_names.deinit(self.allocator);
            self.env.deinit();
            self.allocator.free(self.cwd);
            self.allocator.destroy(self);
        }
    }

    fn addOwner(self: *BuildEnvHandle, owner: []const u8) void {
        if (!self.debug) return;
        const entry = self.owners.get(owner);
        const next = if (entry) |count| count + 1 else 1;
        self.owners.put(self.allocator, owner, next) catch {};
    }

    fn removeOwner(self: *BuildEnvHandle, owner: []const u8) void {
        if (!self.debug) return;
        if (self.owners.get(owner)) |count| {
            if (count <= 1) {
                _ = self.owners.remove(owner);
            } else {
                self.owners.put(self.allocator, owner, count - 1) catch {};
            }
        } else {
            std.debug.print("BuildEnvHandle: release without owner tracking: {s}\n", .{owner});
        }
    }

    fn log(self: *BuildEnvHandle, action: []const u8, owner: []const u8) void {
        if (!self.debug) return;
        std.debug.print("BuildEnvHandle {s}: owner={s} ref_count={d}\n", .{ action, owner, self.ref_count });
    }
};

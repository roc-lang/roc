//! Completion module entry point.
//!
//! This module provides completion context detection, builtin type utilities,
//! and completion item building for the LSP completion system.

const context = @import("context.zig");
const ModuleEnv = @import("can").ModuleEnv;
const CompletionResult = @import("../handlers/completion.zig").CompletionResult;
pub const builtins = @import("builtins.zig");
pub const builder = @import("builder.zig");

pub const CompletionContext = context.CompletionContext;
pub const detectCompletionContext = context.detectCompletionContext;
pub const computeOffset = context.computeOffset;

pub const CompletionBuilder = builder.CompletionBuilder;

/// Scoped local completions for an already checked, in-memory module.
/// `offset` is a UTF-8 byte offset into that module's source, including EOF.
pub fn completeModuleLocals(allocator: std.mem.Allocator, module_env: *ModuleEnv, offset: u32) std.mem.Allocator.Error!CompletionResult {
    std.debug.assert(offset <= module_env.common.source.len);
    const scope_map = @import("../scope_map.zig");
    var scopes = scope_map.ScopeMap.init(allocator);
    defer scopes.deinit();
    try scopes.build(module_env);

    var arena = @import("base").SingleThreadArena.init(allocator);
    errdefer arena.deinit();
    var items: std.ArrayList(@import("../handlers/completion.zig").CompletionItem) = .empty;
    var completion_builder: CompletionBuilder = .{
        .allocator = allocator,
        .strings = arena.allocator(),
        .items = &items,
        .builtin_module_env = null,
        .scopes = .{ .module = .{ .env = module_env, .bindings = scopes.bindings.items } },
    };
    defer completion_builder.deinit();
    try completion_builder.addLocalCompletions(module_env, offset);
    return .{ .items = items.items, .is_incomplete = false, .arena = arena };
}

// Force transitive test compilation of imported modules.
test {
    std.testing.refAllDecls(@import("context.zig"));
    std.testing.refAllDecls(@import("builtins.zig"));
    std.testing.refAllDecls(@import("builder.zig"));
}

const std = @import("std");

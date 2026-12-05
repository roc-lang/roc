//! Platform configurations for test platforms.
//!
//! This module defines configurations for all test platforms, including:
//! - Available targets
//! - Test app discovery
//! - Platform capabilities (native exec, IO specs, valgrind)

const std = @import("std");
const fx_test_specs = @import("fx_test_specs.zig");

/// Target information
pub const TargetInfo = struct {
    name: []const u8,
    requires_linux: bool,
};

/// Simple test file specification (no IO expectations)
pub const SimpleTestSpec = struct {
    /// Path to the roc file (relative to project root)
    roc_file: []const u8,
    /// Description of what the test verifies
    description: []const u8 = "",
};

/// How test apps are discovered for a platform
pub const TestApps = union(enum) {
    /// Single app file (like int)
    single: []const u8,
    /// List of test specs with IO expectations (like fx)
    spec_list: []const fx_test_specs.TestSpec,
    /// List of simple test files without IO specs (like str)
    simple_list: []const SimpleTestSpec,
};

/// Platform configuration
pub const PlatformConfig = struct {
    name: []const u8,
    base_dir: []const u8,
    targets: []const TargetInfo,
    test_apps: TestApps,
    supports_native_exec: bool,
    supports_io_specs: bool,
    valgrind_safe: bool,
};

/// All available cross-compilation targets (superset)
pub const all_cross_targets = [_][]const u8{
    "x64musl",
    "x64v1musl",
    "arm64musl",
    "arm64v1musl",
    "x64glibc",
    "arm64glibc",
    "arm32musl",
    "arm32linux",
};

/// Standard targets for platforms with glibc support
const targets_with_glibc = [_]TargetInfo{
    .{ .name = "x64musl", .requires_linux = false },
    .{ .name = "x64v1musl", .requires_linux = false },
    .{ .name = "arm64musl", .requires_linux = false },
    .{ .name = "arm64v1musl", .requires_linux = false },
    .{ .name = "x64glibc", .requires_linux = true },
    .{ .name = "arm64glibc", .requires_linux = true },
};

/// `int` alone of the glibc platforms lists the arm32 targets.
const targets_int = targets_with_glibc ++ [_]TargetInfo{
    .{ .name = "arm32musl", .requires_linux = false },
    .{ .name = "arm32linux", .requires_linux = true },
};

/// Targets for fx platforms (musl + Windows)
const targets_fx = [_]TargetInfo{
    .{ .name = "x64musl", .requires_linux = false },
    .{ .name = "x64v1musl", .requires_linux = false },
    .{ .name = "arm64musl", .requires_linux = false },
    .{ .name = "arm64v1musl", .requires_linux = false },
    .{ .name = "x64win", .requires_linux = false },
    .{ .name = "arm64win", .requires_linux = false },
};

/// `fx` alone of the platforms sharing `targets_fx` lists arm32.
const targets_fx_with_arm32 = targets_fx ++ [_]TargetInfo{
    .{ .name = "arm32musl", .requires_linux = false },
};

/// Fx-open platform test apps - test effectful apps with open union errors and List(Str) args
const fx_open_tests = [_]SimpleTestSpec{
    .{
        .roc_file = "test/fx-open/app.roc",
        .description = "Basic fx-open app with no args usage",
    },
    .{
        .roc_file = "test/fx-open/method_on_platform_args.roc",
        .description = "Method call on platform-typed args (dispatch resolved via platform requirements)",
    },
    .{
        .roc_file = "test/fx-open/issue_9963_hosted_try_question_mark.roc",
        .description = "Regression test: hosted Try unwrapped with ? widens the closed error row at the use site (issue 9963)",
    },
    .{
        .roc_file = "test/fx-open/issue_11097_bare_and_wrapped_try_runtime.roc",
        .description = "Regression test: a bare and a tag-wrapped ? on one callee cross the return boundary into the composed row (issue 11097)",
    },
    .{
        .roc_file = "test/fx-open/issue_11626_polymorphic_try.roc",
        .description = "Regression test: polymorphic ? payloads keep a shared tail callee's result independent (issue 11626)",
    },
    .{
        .roc_file = "test/fx-open/issue_11469_higher_order_try_error_row.roc",
        .description = "Regression test: a callback's narrower Try crosses a ?-composed return boundary into the wider row (issue 11469)",
    },
    .{
        .roc_file = "test/fx-open/issue_11621_recursive_try.roc",
        .description = "Regression test: a ?-composed error row includes a repeated or self-referential tail (issue 11621)",
    },
    .{
        .roc_file = "test/fx-open/issue_11723_dead_literal_read_after_question.roc",
        .description = "Regression test: an optimized runtime program that never reads a completed compile-time literal still builds (issue 11723)",
    },
    .{
        .roc_file = "test/fx-open/issue_11767_nominal_match_after_flex_dispatch.roc",
        .description = "Regression test: a structural value lifted into a nominal never shares a cell with an imported nominal's backing (issue 11767)",
    },
    .{
        .roc_file = "test/fx-open/issue_11764_same_name_method_relations.roc",
        .description = "Regression test: a method selected through evidence relates its target to every same-name call on one receiver (issue 11764)",
    },
    .{
        .roc_file = "test/fx-open/issue_10270_named_map_err_closure.roc",
        .description = "Regression test: named closure using map_err compiles when its result is propagated with ? (issue 10270)",
    },
    .{
        .roc_file = "test/fx-open/hosted_channels_declared.roc",
        .description = "A hosted result flowing through an annotated binding, an argument, a record field, and a hand-written re-tag keeps the extern at its declared host ABI row",
    },
};

/// Str platform test apps - test cross-module function calls
const str_tests = [_]SimpleTestSpec{
    // Basic test - no module imports from app
    .{
        .roc_file = "test/str/app.roc",
        .description = "Basic app with no platform module imports",
    },

    .{
        .roc_file = "test/str/app_aliased_requirement.roc",
        .description = "A requirement bound to an alias of a generic procedure",
    },
    .{
        .roc_file = "test/str/app_aliased_generic_requirement.roc",
        .description = "A requirement bound to an alias that stays generic",
    },
    .{
        .roc_file = "test/str/app_generic_requirement.roc",
        .description = "A requirement bound to a generic procedure",
    },

    // Direct calls from app to each exposed module
    .{
        .roc_file = "test/str/app_direct_utils.roc",
        .description = "Direct call to Utils (base module, no imports)",
    },
    .{
        .roc_file = "test/str/app_direct_core.roc",
        .description = "Direct call to Core.wrap (Core imports Utils)",
    },
    .{
        .roc_file = "test/str/app_direct_helper.roc",
        .description = "Direct call to Helper.simple (no internal module calls)",
    },
    .{
        .roc_file = "test/str/app_direct_helper2.roc",
        .description = "Direct import of Helper (first in exposes list)",
    },

    // Transitive calls through modules
    .{
        .roc_file = "test/str/app_transitive.roc",
        .description = "Transitive call: app->Helper.wrap_fancy->Core.wrap",
    },
    .{
        .roc_file = "test/str/app_core_tagged.roc",
        .description = "Transitive call: app->Core.wrap_tagged->Utils.tag",
    },

    // Diamond dependency pattern
    .{
        .roc_file = "test/str/app_diamond.roc",
        .description = "Diamond: app->Helper->{Core->Utils, Utils}",
    },

    // Sibling module import (type module pattern)
    .{
        .roc_file = "test/str/app_message.roc",
        .description = "Sibling module import: app imports Message type module",
    },
};

/// All platform configurations
pub const platforms = [_]PlatformConfig{
    // INT PLATFORM - Integer operations
    .{
        .name = "int",
        .base_dir = "test/int",
        .targets = &targets_int,
        .test_apps = .{ .single = "app.roc" },
        .supports_native_exec = true,
        .supports_io_specs = false,
        .valgrind_safe = true,
    },

    // STR PLATFORM - String processing with multi-module tests
    .{
        .name = "str",
        .base_dir = "test/str",
        .targets = &targets_with_glibc,
        .test_apps = .{ .simple_list = &str_tests },
        .supports_native_exec = true,
        .supports_io_specs = false,
        .valgrind_safe = true,
    },

    // FX PLATFORM - Effectful (stdout, stderr, stdin)
    .{
        .name = "fx",
        .base_dir = "test/fx",
        .targets = &targets_fx_with_arm32,
        .test_apps = .{ .spec_list = &fx_test_specs.io_spec_tests },
        .supports_native_exec = true,
        .supports_io_specs = true,
        .valgrind_safe = false, // Has stdin tests
    },

    // FX-OPEN PLATFORM - Effectful with open union errors
    .{
        .name = "fx-open",
        .base_dir = "test/fx-open",
        .targets = &targets_fx,
        .test_apps = .{ .simple_list = &fx_open_tests },
        .supports_native_exec = true,
        .supports_io_specs = false,
        .valgrind_safe = true,
    },
};

/// Find a platform configuration by name
pub fn findPlatform(name: []const u8) ?PlatformConfig {
    for (platforms) |platform| {
        if (std.mem.eql(u8, platform.name, name)) {
            return platform;
        }
    }
    return null;
}

/// Find a target in a platform's target list
pub fn findTarget(platform: PlatformConfig, target_name: []const u8) ?TargetInfo {
    for (platform.targets) |target| {
        if (std.mem.eql(u8, target.name, target_name)) {
            return target;
        }
    }
    return null;
}

test "findPlatform works" {
    const int_platform = findPlatform("int");
    try std.testing.expect(int_platform != null);
    try std.testing.expectEqualStrings("test/int", int_platform.?.base_dir);

    const fx_platform = findPlatform("fx");
    try std.testing.expect(fx_platform != null);
    try std.testing.expect(fx_platform.?.supports_io_specs);

    const unknown = findPlatform("nonexistent");
    try std.testing.expect(unknown == null);
}

test "findTarget works" {
    const int_platform = findPlatform("int").?;

    const musl = findTarget(int_platform, "x64musl");
    try std.testing.expect(musl != null);
    try std.testing.expect(!musl.?.requires_linux);

    const glibc = findTarget(int_platform, "x64glibc");
    try std.testing.expect(glibc != null);
    try std.testing.expect(glibc.?.requires_linux);

    const nonexistent = findTarget(int_platform, "x64windows");
    try std.testing.expect(nonexistent == null);
}

test "fx platform has io specs" {
    const fx_platform = findPlatform("fx").?;
    try std.testing.expect(fx_platform.supports_io_specs);

    switch (fx_platform.test_apps) {
        .spec_list => |specs| {
            try std.testing.expect(specs.len > 0);
        },
        .single, .simple_list => {
            try std.testing.expect(false); // fx should have spec_list
        },
    }
}

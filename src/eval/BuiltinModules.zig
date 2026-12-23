//! Centralized loading and management of builtin modules (Bool, Try, Str, etc.)
//!
//! This struct consolidates all builtin module loading into a single place,
//! using the actual .roc source files (embedded at compile time) rather than
//! duplicated hardcoded strings.

const std = @import("std");
const base = @import("base");
const can = @import("can");
const check = @import("check");
const builtin_static = can.BuiltinStatic;

const CIR = can.CIR;
const Allocator = std.mem.Allocator;
const compiled_builtins = @import("compiled_builtins");
const BuiltinModuleView = builtin_static.BuiltinModuleView;
const BuiltinIndices = CIR.BuiltinIndices;
const CheckedModuleArtifact = check.CheckedArtifact.CheckedModuleArtifact;

/// Centralized container for all builtin modules
pub const BuiltinModules = struct {
    allocator: Allocator,
    /// NON-OWNING handle to the builtin module env. The env wrapper is owned by
    /// `checked_artifact` through `.static_builtin`; the bytes it views are the
    /// compiler executable's static data.
    builtin_module: BuiltinModuleView,
    builtin_indices: BuiltinIndices,
    /// Self-describing frozen artifact whose sub-stores alias static embedded
    /// bytes. `deinit` tears down only the env wrapper, never the static backing.
    checked_artifact: CheckedModuleArtifact,

    pub const InitError = Allocator.Error;

    /// Initialize builtin handles over the baked static ModuleEnv and artifact.
    /// Every thread that reads the builtin artifact's key slots waits on them
    /// through `io`.
    ///
    /// The baked bytes are data the build wrote into the compiler, so they are
    /// checked only in Debug builds (design.md "Cache storage"), where a
    /// mismatch is a compiler invariant.
    pub fn init(allocator: Allocator, io: std.Io) InitError!BuiltinModules {
        const indices = compiled_builtins.builtinIndices(CIR);
        if (base.checks_cache_contents and !builtin_static.builtinManifestMatches(
            compiled_builtins.builtin_type_registry_hash,
            compiled_builtins.builtin_indices_layout_hash,
        )) base.invariant("the embedded Builtin indices were generated for another builtin type registry", .{});

        var builtin_module = try builtin_static.moduleView(allocator, compiled_builtins.builtin_bin[0..], "Builtin", compiled_builtins.builtin_source);
        errdefer builtin_module.deinit();
        builtin_module.env.source_path = base.source_root.builtin ++ "/Builtin.roc";

        if (base.checks_cache_contents and !builtin_static.builtinIndicesMatch(builtin_module.env, indices)) {
            base.invariant("the embedded Builtin indices do not name the embedded Builtin module's declarations", .{});
        }

        // The baked blob is the serialized artifact followed by a layout-version
        // trailer, which `viewStaticBuiltin` strips before relocating.
        var checked_artifact = CheckedModuleArtifact.viewStaticBuiltin(
            compiled_builtins.builtin_artifact_bin,
            allocator,
            .{ .static_builtin = builtin_module.env },
        );
        try checked_artifact.attachSealedTypes(allocator, io);

        return BuiltinModules{
            .allocator = allocator,
            .builtin_module = builtin_module,
            .builtin_indices = indices,
            .checked_artifact = checked_artifact,
        };
    }

    /// Clean up the small view objects. Static builtin bytes remain owned by the
    /// compiler executable for the process lifetime.
    pub fn deinit(self: *BuiltinModules) void {
        self.checked_artifact.deinit(self.allocator);
    }
};

test "baked Builtin completes requested roots for both lowering strategies" {
    var modules = try BuiltinModules.init(std.testing.allocator, std.testing.io);
    defer modules.deinit();
    try std.testing.expect(!modules.checked_artifact.hasUnevaluatedRequests(.lss));
    try std.testing.expect(!modules.checked_artifact.hasUnevaluatedRequests(.boxy));
}

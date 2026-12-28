//! Static views and validation for compiler-embedded builtins.

const std = @import("std");
const Allocator = std.mem.Allocator;
const base = @import("base");
const collections = @import("collections");

const ModuleEnv = @import("ModuleEnv.zig");
const CIR = @import("CIR.zig");
const CompactWriter = collections.CompactWriter;

/// A tiny owned wrapper around a ModuleEnv whose internal slices point at static builtin bytes.
pub const BuiltinModuleView = struct {
    env: *ModuleEnv,
    gpa: Allocator,

    /// Destroy the wrapper ModuleEnv. Its lists borrow the static builtin
    /// bytes, which `deinit` never frees.
    pub fn deinit(self: *BuiltinModuleView) void {
        self.env.deinit();
        self.gpa.destroy(self.env);
        self.* = undefined;
    }
};

/// Build a ModuleEnv view over aligned static Builtin.bin bytes without copying
/// the backing data. The bytes are data the build wrote into the compiler, so
/// they are checked only in Debug builds (design.md "Cache storage").
pub fn moduleView(
    gpa: Allocator,
    backing: []align(CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits()) const u8,
    module_name: []const u8,
    source: []const u8,
) Allocator.Error!BuiltinModuleView {
    if (base.checks_cache_contents and backing.len < @sizeOf(ModuleEnv.Serialized)) {
        base.invariant("the embedded Builtin module is shorter than its header", .{});
    }

    const serialized: *const ModuleEnv.Serialized = @ptrCast(@alignCast(backing.ptr));
    const env = try gpa.create(ModuleEnv);
    errdefer gpa.destroy(env);

    env.* = try serialized.viewStatic(
        backing,
        gpa,
        source,
        module_name,
    );
    errdefer env.deinit();

    // Checked publication can request many keys from this frozen source view.
    // Share its lazy rank generation across those walks without touching the
    // embedded interner or adding anything to the serialized representation.
    try env.common.idents.enableTextRanks(gpa);

    return .{
        .env = env,
        .gpa = gpa,
    };
}

/// Whether generated builtin metadata matches the compiler's current builtin registry.
pub fn builtinManifestMatches(registry_hash: u64, indices_layout_hash: u64) bool {
    return registry_hash == CIR.BUILTIN_TYPE_REGISTRY_HASH and indices_layout_hash == CIR.BUILTIN_INDICES_LAYOUT_HASH;
}

/// Whether generated builtin indices point at the expected declarations in the static module.
pub fn builtinIndicesMatch(env: *const ModuleEnv, indices: CIR.BuiltinIndices) bool {
    inline for (CIR.builtin_type_specs) |spec| {
        const stmt_idx = @field(indices, spec.type_field);
        const stmt_name = statementQualifiedName(env, stmt_idx) orelse return false;
        if (!std.mem.eql(u8, stmt_name, spec.qualified_name)) return false;

        const ident = @field(indices, spec.ident_field);
        if (!std.mem.eql(u8, env.getIdentText(ident), spec.qualified_name)) return false;
    }

    if (!std.mem.eql(u8, env.getIdentText(indices.ok_ident), "Ok")) return false;
    if (!std.mem.eql(u8, env.getIdentText(indices.err_ident), "Err")) return false;

    const all_stmts = env.store.sliceStatements(env.all_statements);
    for (all_stmts) |stmt_idx| {
        const stmt = env.store.statementAs(stmt_idx, .s_nominal_decl) orelse continue;
        const header_idx = stmt.header;
        const header = env.store.getTypeHeader(header_idx);
        const name = env.getIdentText(header.name);
        if (isBuiltinContainerName(name)) continue;
        // The registry lists the types the Builtin type's block declares.
        // A type declared beside it is private to the module.
        if (!std.mem.startsWith(u8, name, "Builtin.")) continue;
        if (!indicesContainStatement(indices, stmt_idx)) return false;
    }
    return true;
}

fn statementQualifiedName(env: *const ModuleEnv, stmt_idx: CIR.Statement.Idx) ?[]const u8 {
    if (@backingInt(stmt_idx) >= env.store.nodes.len()) return null;
    const stmt = env.store.getStatement(stmt_idx);
    const header_idx = if (stmt == .s_nominal_decl)
        stmt.s_nominal_decl.header
    else if (stmt == .s_alias_decl)
        stmt.s_alias_decl.header
    else
        return null;
    const header = env.store.getTypeHeader(header_idx);
    return env.getIdentText(header.name);
}

fn isBuiltinContainerName(name: []const u8) bool {
    inline for (CIR.builtin_type_container_names) |container_name| {
        if (std.mem.eql(u8, name, container_name)) return true;
    }
    return false;
}

fn indicesContainStatement(indices: CIR.BuiltinIndices, stmt_idx: CIR.Statement.Idx) bool {
    inline for (CIR.builtin_type_specs) |spec| {
        if (@field(indices, spec.type_field) == stmt_idx) return true;
    }
    return false;
}

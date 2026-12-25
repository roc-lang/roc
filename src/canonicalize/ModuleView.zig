//! One module as another module's import resolution and checking read it.
//!
//! A module's own checking keeps writing to its syntax, identifiers and solver
//! store after the module has published its interface, so everything read here
//! comes from that interface. A module nothing is still checking (this one,
//! Builtin, or one only canonicalization has seen) is read from its own
//! environment. Whoever builds the view says which it is.

const std = @import("std");
const base = @import("base");
const types_mod = @import("types");
const collections = @import("collections");

const CIR = @import("CIR.zig");
const ModuleEnv = @import("ModuleEnv.zig");
const ModuleInterface = @import("ModuleInterface.zig");
const BuiltinLowLevel = @import("BuiltinLowLevel.zig");

const Ident = base.Ident;
const Var = types_mod.Var;
const Self = @This();

/// Identifies the module. Only what checking never changes may be read from it
/// directly: its name, kind, role and content identity.
env: *const ModuleEnv,
/// Null when the module's own environment is read.
interface: ?*const ModuleInterface,

/// Read a module nothing is still checking, or the one doing the reading.
pub fn source(env: *const ModuleEnv) Self {
    return .{ .env = env, .interface = null };
}

/// Read a module that has published its interface. Builtin publishes none: it
/// is complete before any module that imports it is checked.
pub fn imported(env: *const ModuleEnv) Self {
    if (env.module_role == .builtin) return source(env);
    return .{ .env = env, .interface = if (env.checking_dependency.interface) |*interface|
        interface
    else
        base.invariant("a module reads an import only after its interface is published", .{}) };
}

/// The store the module's types are read from.
pub fn store(self: Self) *const types_mod.Store {
    return if (self.interface) |interface| &interface.types else &self.env.types;
}

/// The variable in `store` holding the type of one of the module's nodes.
pub fn varOf(self: Self, node_idx: CIR.Node.Idx) Var {
    return if (self.interface) |interface| interface.varOf(@backingInt(node_idx)) else ModuleEnv.varFrom(node_idx);
}

/// The generated-codec requirements of the scheme at a node.
pub fn codecRequirements(self: Self, node_idx: CIR.Node.Idx) []const ModuleEnv.BindingSchemeCodecRequirement {
    return if (self.interface) |interface| interface.codecRequirementsOf(@backingInt(node_idx)) else self.env.bindingSchemeCodecRequirementsForNode(node_idx);
}

/// Whether a node's type is a scheme its uses instantiate.
pub fn isBindingScheme(self: Self, node_idx: CIR.Node.Idx) bool {
    return if (self.interface) |interface| interface.isBindingScheme(@backingInt(node_idx)) else self.env.nodeIsBindingScheme(node_idx);
}

/// What the module exposes under `name`.
pub fn exposed(self: Self, name: []const u8) ?collections.ExposedItemTarget {
    if (self.interface) |interface| return interface.exposed(name);
    return self.env.getExposedTargetById(self.env.common.findIdent(name) orelse return null);
}

/// The declaration a type module's own name denotes, or null for any other
/// module.
pub fn mainType(self: Self) ?CIR.Statement.Idx {
    return if (self.interface) |interface| interface.main_type.get() else sourceMainType(self.env);
}

/// `mainType`, read from the module's own syntax. A module's name is its
/// identity as a dependency and can include a path, so the declaration is
/// found by the name its source gives it.
pub fn sourceMainType(env: *const ModuleEnv) ?CIR.Statement.Idx {
    const name = switch (env.module_kind) {
        .type_module => |name| name,
        .default_app, .app, .package, .platform, .hosted, .module, .malformed => return null,
    };
    return @fromBackingInt(env.getExposedTypeNodeIndexById(name) orelse return null);
}

/// The method the type declared at `owner` declares under `name`.
pub fn method(self: Self, owner: u32, name: []const u8) ?ModuleEnv.MethodBinding {
    if (self.interface) |interface| return interface.method(owner, name);
    return self.env.lookupMethodBindingForMethodOwnerConst(
        .initSelf(@fromBackingInt(@intCast(owner))),
        self.env.common.findIdent(name) orelse return null,
    );
}

/// The kind of type declaration at `node`, or null when it is none.
pub fn declarationKind(self: Self, node: u32) ?ModuleInterface.Declaration.Kind {
    if (self.interface) |interface| return if (interface.declaration(node)) |declaration| declaration.kind else null;
    return sourceDeclarationKind(self.env, @fromBackingInt(@intCast(node)));
}

/// The kind of type declaration a statement of `env` is, or null when it is
/// none.
pub fn sourceDeclarationKind(env: *const ModuleEnv, statement: CIR.Statement.Idx) ?ModuleInterface.Declaration.Kind {
    return switch (env.store.statementKind(statement)) {
        .s_alias_decl => .alias,
        .s_nominal_decl => .nominal,
        .s_where_alias_decl => .where_alias,
        .s_runtime_error => .rejected,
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
        .s_type_anno,
        .s_type_var_alias,
        => null,
    };
}

/// The name of the type declaration at `node`, or null when it has none.
pub fn declarationName(self: Self, node: u32) ?[]const u8 {
    if (self.interface) |interface| {
        const declaration = interface.declaration(node) orelse return null;
        return if (declaration.kind == .rejected) null else interface.idents.getText(declaration.name);
    }
    const name = sourceDeclarationName(self.env, @fromBackingInt(@intCast(node))) orelse return null;
    return self.env.getIdent(name);
}

/// The name in a type declaration's header, or null when the statement has no
/// header.
pub fn sourceDeclarationName(env: *const ModuleEnv, statement: CIR.Statement.Idx) ?Ident.Idx {
    const kind = sourceDeclarationKind(env, statement) orelse return null;
    const view = env.store.statementView(statement);
    const header = switch (kind) {
        .alias => view.s_alias_decl.get(.header),
        .nominal => view.s_nominal_decl.get(.header),
        .where_alias => view.s_where_alias_decl.get(.header),
        .rejected => return null,
    };
    return env.store.getTypeHeader(header).name;
}

/// A type declaration, by the content identity of the module it is in.
pub const DeclarationTarget = struct {
    module: base.ModuleIdentity.Hash,
    node: u32,
};

/// The declaration an alias names, when its whole annotation is a plain type
/// reference. This is how a re-exported type (`Files : Resource.Files`)
/// reaches the module it was declared in.
pub fn aliasTarget(self: Self, node: u32) ?DeclarationTarget {
    if (self.interface) |interface| {
        const declaration = interface.declaration(node) orelse return null;
        const module = declaration.alias_module.get() orelse return null;
        return .{ .module = interface.identityHash(module).*, .node = declaration.alias_node };
    }
    return sourceAliasTarget(self.env, @fromBackingInt(@intCast(node)));
}

/// `aliasTarget`, read from the declaring module's own syntax.
pub fn sourceAliasTarget(env: *const ModuleEnv, statement: CIR.Statement.Idx) ?DeclarationTarget {
    if (sourceDeclarationKind(env, statement) != .alias) return null;
    const anno = env.store.statementView(statement).s_alias_decl.get(.anno);
    const anno_base = switch (env.store.typeAnnoKind(anno)) {
        .lookup => env.store.typeAnnoView(anno).lookup.get(.base),
        .apply => env.store.typeAnnoView(anno).apply.get(.base),
        .rigid_var,
        .rigid_var_lookup,
        .underscore,
        .tag_union,
        .tag,
        .tuple,
        .record,
        .@"fn",
        .parens,
        .malformed,
        => return null,
    };
    return switch (anno_base) {
        .local => |local| .{
            .module = (env.contentIdentityHash() orelse return null).*,
            .node = @backingInt(local.decl_idx),
        },
        .external => |external| .{
            .module = env.moduleIdentityHash(env.importIdentity(external.module_idx) orelse return null).*,
            .node = external.target_node_idx,
        },
        .external_identity => |external| .{
            .module = env.moduleIdentityHash(external.module_identity).*,
            .node = external.target_node_idx,
        },
        .builtin, .pending => null,
    };
}

/// The definition the value at `node` belongs to.
pub fn definitionOfNode(self: Self, node: CIR.Node.Idx) ?CIR.Def.Idx {
    return if (self.interface) |interface| interface.definitionOfNode(@backingInt(node)) else self.env.topLevelDefOwner(node);
}

/// The definition whose own node is `node`. A name a destructure binds is
/// published at its binder's node, which is no definition's.
pub fn definitionAtNode(self: Self, node: CIR.Node.Idx) ?CIR.Def.Idx {
    const def = self.definitionOfNode(node) orelse return null;
    return if (@backingInt(def) == @backingInt(node)) def else null;
}

/// The node of a where alias's parameter, or null past the last one.
pub fn whereAliasParameter(self: Self, node: u32, index: usize) ?CIR.Node.Idx {
    if (self.interface) |interface| {
        const range = interface.declaration(node).?.parameters;
        return if (index < range.len) @fromBackingInt(@intCast(interface.parameter_nodes.items()[range.start + index])) else null;
    }
    const alias = self.env.store.statementView(@fromBackingInt(@intCast(node))).s_where_alias_decl;
    const parameters = self.env.store.sliceTypeAnnos(self.env.store.getTypeHeader(alias.get(.header)).args);
    return if (index < parameters.len) ModuleEnv.nodeIdxFrom(parameters[index]) else null;
}

/// The pattern a definition binds.
pub fn definitionPattern(self: Self, def: CIR.Def.Idx) CIR.Pattern.Idx {
    return if (self.interface) |interface| interface.definition(def).pattern else self.env.store.getDef(def).pattern;
}

/// Whether a definition is a function its platform's host provides.
pub fn isHosted(self: Self, def: CIR.Def.Idx) bool {
    if (self.interface) |interface| return interface.definition(def).is_hosted != 0;
    return self.env.store.exprKind(self.env.store.getDef(def).expr) == .e_hosted_lambda;
}

/// Whether a definition has an annotation that was rejected.
pub fn annotationErroneous(self: Self, def: CIR.Def.Idx) bool {
    if (self.interface) |interface| return interface.definition(def).annotation_erroneous != 0;
    const annotation = self.env.store.getDef(def).annotation orelse return false;
    return self.env.store.getAnnotation(annotation).erroneous;
}

/// What a use of a definition refers to.
pub const Use = union(ModuleInterface.Definition.Use) {
    value,
    derived_method: @FieldType(CIR.Expr, "e_derived_method"),
    /// A declaration with an annotation and no body.
    valueless,
    /// A request for a generated method that cannot be generated, which is
    /// reported at the declaration.
    unsupported_generated_method,
    /// A hosted declaration whose annotation is no effectful function, which
    /// is reported at the declaration.
    non_effectful_hosted,
    /// An erroneous annotation declares no type, so each use is erroneous at
    /// the use (design.md "Every Rejection Is Explicit Recovery").
    erroneous_annotation,

    /// Whether the definition is a declaration with nothing to evaluate.
    pub fn isValueless(self: Use) bool {
        return self == .valueless or self == .unsupported_generated_method;
    }
};

/// What a use of `def` refers to.
pub fn use(self: Self, def: CIR.Def.Idx) Use {
    if (self.interface) |interface| {
        const definition = interface.definition(def);
        return switch (definition.use) {
            .derived_method => .{ .derived_method = .{
                .ident = definition.derived_ident,
                .kind = @fromBackingInt(@intCast(definition.derived_kind)),
                .owner = @fromBackingInt(@intCast(definition.derived_owner)),
            } },
            inline .value, .valueless, .unsupported_generated_method, .non_effectful_hosted, .erroneous_annotation => |tag| tag,
        };
    }
    const annotation = self.env.store.getDef(def).annotation orelse return sourceUse(self.env, def, null);
    return sourceUse(self.env, def, self.env.types.resolveThroughAliases(ModuleEnv.varFrom(annotation)).desc.content);
}

/// `use`, read from the declaring module's own syntax and the type its
/// annotation, if any, gives.
pub fn sourceUse(env: *const ModuleEnv, def_idx: CIR.Def.Idx, annotated: ?types_mod.Content) Use {
    const def = env.store.getDef(def_idx);
    switch (env.store.exprKind(def.expr)) {
        .e_derived_method => return .{ .derived_method = env.store.exprView(def.expr).e_derived_method.decode() },
        .e_anno_only => {
            const declaration = env.store.exprView(def.expr).e_anno_only.decode();
            if (BuiltinLowLevel.isBuiltinModule(env) and BuiltinLowLevel.isIntrinsicAnnotation(env, declaration.ident)) return .value;
            return if (declaration.kind == .unsupported_generated_method) .unsupported_generated_method else .valueless;
        },
        .e_hosted_lambda => if (annotated) |content| {
            // An annotation that failed to resolve has already been reported,
            // so it adds no second report here.
            const effectful = switch (content) {
                .alias => unreachable, // the caller reads the type through its aliases
                .err => true,
                .structure => |flat| flat == .fn_effectful,
                .flex, .rigid, .field_presence => false,
            };
            if (!effectful) return .non_effectful_hosted;
        },
        else => {},
    }
    const annotation = def.annotation orelse return .value;
    return if (env.store.getAnnotation(annotation).erroneous) .erroneous_annotation else .value;
}

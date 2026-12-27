//! What a module's importers read while they check: a self-contained copy of
//! every type the module's checking interface publishes, and of the names,
//! declarations, definitions and methods an importer looks up in it. An
//! importer never reads the module's solver store, syntax or identifiers,
//! which the module's own checking still changes after it publishes.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const types_mod = @import("types");

const Allocator = std.mem.Allocator;
const CompactWriter = collections.CompactWriter;
const Ident = base.Ident;
const Var = types_mod.Var;
const ModuleEnv = @import("ModuleEnv.zig");
const CIR = @import("CIR.zig");
const CodecRequirement = ModuleEnv.BindingSchemeCodecRequirement;
const Positions = base.annotation_positions.Positions;
const Hash = base.ModuleIdentity.Hash;

const Self = @This();

/// The published type of one source node.
pub const Root = extern struct {
    node: u32,
    type_var: u32,
    /// Whether the type is a scheme its uses instantiate.
    is_binding_scheme: u32 = 0,

    pub const SafeList = collections.SafeList(@This());

    pub fn lessThan(_: void, a: Root, b: Root) bool {
        return a.node < b.node;
    }
};

/// Where one platform requirement's identity variables lie in
/// `requirement_identities`.
pub const IdentityRange = extern struct {
    start: u32,
    len: u32,

    pub const SafeList = collections.SafeList(@This());
};

/// A name the module exposes, and what it names.
pub const Exposure = extern struct {
    name: Ident.Idx,
    target: collections.ExposedItemTarget,

    pub const SafeList = collections.SafeList(@This());

    pub fn lessThan(_: void, a: Exposure, b: Exposure) bool {
        return identOrder(a.name, b.name) == .lt;
    }
};

/// A method the module declares on one of its own types.
pub const Method = extern struct {
    owner: u32,
    name: Ident.Idx,
    binding: ModuleEnv.MethodBinding,

    pub const SafeList = collections.SafeList(@This());

    fn order(owner: u32, name: Ident.Idx, entry: Method) std.math.Order {
        const owners = std.math.order(owner, entry.owner);
        return if (owners == .eq) identOrder(name, entry.name) else owners;
    }

    pub fn lessThan(_: void, a: Method, b: Method) bool {
        return order(a.owner, a.name, b) == .lt;
    }
};

/// A type declaration of the module.
pub const Declaration = extern struct {
    node: u32,
    kind: Kind,
    name: Ident.Idx,
    /// What an alias whose whole annotation refers to one declaration names:
    /// the module's index in `identities`, and the declaration's node there.
    alias_module: collections.OptionalId(base.ModuleIdentity.Idx),
    alias_node: u32,
    /// A where alias's parameters, in `parameter_nodes`.
    parameters: IdentityRange,
    /// Where each formal of an alias or nominal type stands, in `positions`.
    positions: IdentityRange,
    formals: Formals,

    pub const Kind = enum(u32) { alias, nominal, where_alias, rejected };

    /// What `positions` says about the declaration's formals.
    pub const Formals = enum(u32) {
        /// The declaration is no type, or its body names a rejected one.
        invalid,
        /// The abstract type a platform's `for` clause declares. Its
        /// arguments stand wherever a builtin type's do.
        abstract,
        positioned,
    };

    pub const SafeList = collections.SafeList(@This());

    pub fn lessThan(_: void, a: Declaration, b: Declaration) bool {
        return a.node < b.node;
    }
};

/// A value definition of the module, as a use of it is checked.
pub const Definition = extern struct {
    def: CIR.Def.Idx,
    pattern: CIR.Pattern.Idx,
    use: Use,
    /// Whether the definition is a function its platform's host provides.
    is_hosted: u32,
    /// Whether the definition has an annotation that was rejected.
    annotation_erroneous: u32,
    /// For a derived method, what it derives.
    derived_ident: Ident.Idx,
    derived_kind: u32,
    derived_owner: u32,

    pub const Use = enum(u32) { value, derived_method, valueless, unsupported_generated_method, non_effectful_hosted, erroneous_annotation };

    pub const SafeList = collections.SafeList(@This());

    pub fn lessThan(_: void, a: Definition, b: Definition) bool {
        return @backingInt(a.def) < @backingInt(b.def);
    }
};

/// The definition that a node importers name a value by belongs to.
pub const ValueNode = extern struct {
    node: u32,
    def: CIR.Def.Idx,

    pub const SafeList = collections.SafeList(@This());

    pub fn lessThan(_: void, a: ValueNode, b: ValueNode) bool {
        return a.node < b.node;
    }
};

fn identOrder(a: Ident.Idx, b: Ident.Idx) std.math.Order {
    return std.math.order(@as(u32, @bitCast(a)), @as(u32, @bitCast(b)));
}

types: types_mod.Store,
/// Every name the interface's types and tables refer to.
idents: Ident.Store,
/// Sorted by name.
exposures: Exposure.SafeList = .{},
/// Sorted by owner, then name.
methods: Method.SafeList = .{},
/// Sorted by node.
declarations: Declaration.SafeList = .{},
parameter_nodes: collections.SafeList(u32) = .{},
positions: collections.SafeList(Positions) = .{},
/// Sorted by definition.
definitions: Definition.SafeList = .{},
/// Sorted by node.
value_nodes: ValueNode.SafeList = .{},
identities: base.SerialStringInterner,
/// One display identifier per identity. Diagnostics only.
identity_displays: collections.SafeList(Ident.Idx),
self_identity: collections.OptionalId(base.ModuleIdentity.Idx),
/// The declaration a type module's own name denotes.
main_type: collections.OptionalId(CIR.Statement.Idx) = .none,
/// Sorted by node, one entry per node.
roots: Root.SafeList,
/// The generated-codec relations of the published binding schemes, grouped by
/// node in ascending order. Their variables and constraints belong to `types`.
codec_requirements: CodecRequirement.SafeList,
/// Each platform requirement's identity variables in canonical slot order, one
/// range per entry of the module's `requires_types`.
requirement_identities: collections.SafeList(Var),
requirement_identity_ranges: IdentityRange.SafeList,
/// The one allocation every column above borrows, once `pack` has made it.
/// Null while the interface is being built, and for one loaded in place inside
/// a cache entry, which the module's environment owns.
block: ?[]align(CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits()) u8 = null,

/// The columns that hold no type variables.
const tables = .{ "exposures", "methods", "declarations", "parameter_nodes", "positions", "definitions", "value_nodes" };

/// Put every table in the order its lookups search.
pub fn sortTables(self: *Self) void {
    std.mem.sort(Root, self.roots.items(), {}, Root.lessThan);
    std.mem.sort(CodecRequirement, self.codec_requirements.items(), {}, struct {
        fn lessThan(_: void, a: CodecRequirement, b: CodecRequirement) bool {
            return a.node_idx < b.node_idx;
        }
    }.lessThan);
    std.mem.sort(Exposure, self.exposures.items(), {}, Exposure.lessThan);
    std.mem.sort(Method, self.methods.items(), {}, Method.lessThan);
    std.mem.sort(Declaration, self.declarations.items(), {}, Declaration.lessThan);
    std.mem.sort(Definition, self.definitions.items(), {}, Definition.lessThan);
    std.mem.sort(ValueNode, self.value_nodes.items(), {}, ValueNode.lessThan);
}

/// What the module exposes under `name`.
pub fn exposed(self: *const Self, name: []const u8) ?collections.ExposedItemTarget {
    const ident = self.idents.findByString(name) orelse return null;
    const entries = self.exposures.items();
    const index = std.sort.binarySearch(Exposure, entries, ident, struct {
        fn order(wanted: Ident.Idx, entry: Exposure) std.math.Order {
            return identOrder(wanted, entry.name);
        }
    }.order) orelse return null;
    return entries[index].target;
}

/// The method the declaration at `owner` declares under `name`.
pub fn method(self: *const Self, owner: u32, name: []const u8) ?ModuleEnv.MethodBinding {
    const ident = self.idents.findByString(name) orelse return null;
    const Wanted = struct { owner: u32, name: Ident.Idx };
    const entries = self.methods.items();
    const index = std.sort.binarySearch(Method, entries, Wanted{ .owner = owner, .name = ident }, struct {
        fn order(wanted: Wanted, entry: Method) std.math.Order {
            return Method.order(wanted.owner, wanted.name, entry);
        }
    }.order) orelse return null;
    return entries[index].binding;
}

/// The type declaration at `node`, when that node is one.
pub fn declaration(self: *const Self, node: u32) ?*const Declaration {
    const entries = self.declarations.items();
    const index = std.sort.binarySearch(Declaration, entries, node, struct {
        fn order(wanted: u32, entry: Declaration) std.math.Order {
            return std.math.order(wanted, entry.node);
        }
    }.order) orelse return null;
    return &entries[index];
}

/// The definition `def`. Asking for one the producer did not publish is a
/// compiler bug.
pub fn definition(self: *const Self, def: CIR.Def.Idx) *const Definition {
    const entries = self.definitions.items();
    const index = std.sort.binarySearch(Definition, entries, def, struct {
        fn order(wanted: CIR.Def.Idx, entry: Definition) std.math.Order {
            return std.math.order(@backingInt(wanted), @backingInt(entry.def));
        }
    }.order) orelse base.invariant("an importer read definition {d}, which its producer did not publish", .{@backingInt(def)});
    return &entries[index];
}

/// The definition the value at `node` belongs to.
pub fn definitionOfNode(self: *const Self, node: u32) ?CIR.Def.Idx {
    const entries = self.value_nodes.items();
    const index = std.sort.binarySearch(ValueNode, entries, node, struct {
        fn order(wanted: u32, entry: ValueNode) std.math.Order {
            return std.math.order(wanted, entry.node);
        }
    }.order) orelse return null;
    return entries[index].def;
}

/// An empty interface, ready to be written.
pub fn init(gpa: Allocator) Allocator.Error!Self {
    var types = try types_mod.Store.initCapacity(gpa, 256, 256);
    errdefer types.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 64);
    errdefer idents.deinit(gpa);
    return .{
        .types = types,
        .idents = idents,
        .identities = try base.SerialStringInterner.initCapacity(gpa, 16),
        .identity_displays = .{},
        .self_identity = .none,
        .roots = .{},
        .codec_requirements = .{},
        .requirement_identities = .{},
        .requirement_identity_ranges = .{},
    };
}

/// Move every column of a finished interface into one block that holds exactly
/// its entries. A module keeps its interface for as long as anything can
/// import it, so none of the room its columns grew into is kept with it.
pub fn pack(self: *Self, gpa: Allocator) Allocator.Error!void {
    std.debug.assert(self.block == null);
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    var writer = CompactWriter.init();
    const header = try writer.appendAlloc(arena.allocator(), Serialized);
    try header.serialize(self, arena.allocator(), &writer);
    const block = try gpa.alignedAlloc(u8, CompactWriter.SERIALIZATION_ALIGNMENT, writer.total_bytes);
    _ = writer.writeToBuffer(block) catch unreachable; // block has exactly writer.total_bytes bytes
    const packed_header: *const Serialized = @ptrCast(block.ptr);
    var interface = packed_header.deserializeInto(@intFromPtr(block.ptr), gpa, .sealed);
    interface.block = block;
    self.deinit(gpa);
    self.* = interface;
}

pub fn deinit(self: *Self, gpa: Allocator) void {
    self.types.deinit();
    inline for (tables) |name| @field(self, name).deinit(gpa);
    self.idents.deinit(gpa);
    self.identities.deinit(gpa);
    self.identity_displays.deinit(gpa);
    self.roots.deinit(gpa);
    self.codec_requirements.deinit(gpa);
    self.requirement_identities.deinit(gpa);
    self.requirement_identity_ranges.deinit(gpa);
    // The columns above borrow the block, so it goes last.
    if (self.block) |block| gpa.free(block);
}

/// Hand every variable and constraint index this interface records outside its
/// store to `visitor`, as sealing the store needs them
/// (`types.Store.canonicalizeAndSeal`).
pub fn visitSealHolders(self: *Self, visitor: anytype) void {
    for (self.roots.items()) |*root| visitor.rawVar(&root.type_var);
    for (self.codec_requirements.items()) |*requirement| {
        visitor.rawVar(&requirement.scheme_root);
        visitor.rawVar(&requirement.receiver_var);
        visitor.constraintIndex(&requirement.constraint_index);
    }
    for (self.requirement_identities.items()) |*identity| visitor.typeVar(identity);
}

/// The content identity hash of an identity index in this interface's table.
pub fn identityHash(self: *const Self, identity: base.ModuleIdentity.Idx) *const base.ModuleIdentity.Hash {
    const bytes = self.identities.getText(@backingInt(identity));
    std.debug.assert(bytes.len == @sizeOf(base.ModuleIdentity.Hash));
    return @ptrCast(bytes.ptr);
}

/// The identity variables of the platform requirement at `index`.
pub fn requirementIdentities(self: *const Self, index: usize) []const Var {
    const range = self.requirement_identity_ranges.items()[index];
    return self.requirement_identities.items()[range.start..][0..range.len];
}

/// The variable in `types` that holds the published type of `node`.
pub fn varOf(self: *const Self, node: u32) Var {
    return @fromBackingInt(self.rootAt(node).type_var);
}

/// The published type of `node`. Asking for a node the producer did not
/// publish is a compiler bug.
fn rootAt(self: *const Self, node: u32) *const Root {
    const roots = self.roots.items();
    const index = std.sort.binarySearch(Root, roots, node, struct {
        fn order(wanted: u32, root: Root) std.math.Order {
            return std.math.order(wanted, root.node);
        }
    }.order) orelse base.invariant("an importer read the type of node {d}, which its producer did not publish", .{node});
    return &roots[index];
}

/// Whether the type published for `node` is a scheme its uses instantiate.
pub fn isBindingScheme(self: *const Self, node: u32) bool {
    return self.rootAt(node).is_binding_scheme != 0;
}

/// The codec relations of the published scheme at `node`.
pub fn codecRequirementsOf(self: *const Self, node: u32) []const CodecRequirement {
    const range = std.sort.equalRange(CodecRequirement, self.codec_requirements.items(), node, struct {
        fn order(wanted: u32, requirement: CodecRequirement) std.math.Order {
            return std.math.order(wanted, requirement.node_idx);
        }
    }.order);
    return self.codec_requirements.items()[range[0]..range[1]];
}

/// Persisted form, relocated in place inside a cache entry.
pub const Serialized = extern struct {
    types: types_mod.Store.Serialized,
    exposures: Exposure.SafeList.Serialized,
    methods: Method.SafeList.Serialized,
    declarations: Declaration.SafeList.Serialized,
    parameter_nodes: collections.SafeList(u32).Serialized,
    positions: collections.SafeList(Positions).Serialized,
    definitions: Definition.SafeList.Serialized,
    value_nodes: ValueNode.SafeList.Serialized,
    idents: Ident.Store.Serialized,
    identities: base.SerialStringInterner.Serialized,
    identity_displays: collections.SafeList(Ident.Idx).Serialized,
    roots: Root.SafeList.Serialized,
    codec_requirements: CodecRequirement.SafeList.Serialized,
    requirement_identities: collections.SafeList(Var).Serialized,
    requirement_identity_ranges: IdentityRange.SafeList.Serialized,
    self_identity: u32,
    main_type: u32,

    pub fn serialize(self: *Serialized, value: *const Self, allocator: Allocator, writer: *CompactWriter) Allocator.Error!void {
        try self.types.serialize(&value.types, allocator, writer);
        inline for (tables) |name| try @field(self, name).serialize(&@field(value, name), allocator, writer);
        try self.idents.serialize(&value.idents, allocator, writer);
        try self.identities.serialize(&value.identities, allocator, writer);
        try self.identity_displays.serialize(&value.identity_displays, allocator, writer);
        try self.roots.serialize(&value.roots, allocator, writer);
        try self.codec_requirements.serialize(&value.codec_requirements, allocator, writer);
        try self.requirement_identities.serialize(&value.requirement_identities, allocator, writer);
        try self.requirement_identity_ranges.serialize(&value.requirement_identity_ranges, allocator, writer);
        self.self_identity = @backingInt(value.self_identity);
        self.main_type = @backingInt(value.main_type);
    }

    pub fn deserializeInto(self: *const Serialized, address: usize, gpa: Allocator, access: types_mod.LoadedAccess) Self {
        return .{
            .exposures = self.exposures.deserializeInto(address),
            .methods = self.methods.deserializeInto(address),
            .declarations = self.declarations.deserializeInto(address),
            .parameter_nodes = self.parameter_nodes.deserializeInto(address),
            .positions = self.positions.deserializeInto(address),
            .definitions = self.definitions.deserializeInto(address),
            .value_nodes = self.value_nodes.deserializeInto(address),
            .types = self.types.deserializeInto(address, gpa, access),
            .idents = self.idents.deserializeInto(address),
            .identities = self.identities.deserialize(address),
            .identity_displays = self.identity_displays.deserializeInto(address),
            .roots = self.roots.deserializeInto(address),
            .codec_requirements = self.codec_requirements.deserializeInto(address),
            .requirement_identities = self.requirement_identities.deserializeInto(address),
            .requirement_identity_ranges = self.requirement_identity_ranges.deserializeInto(address),
            .self_identity = @fromBackingInt(self.self_identity),
            .main_type = @fromBackingInt(self.main_type),
        };
    }
};

fn testPackedInterface(gpa: Allocator) Allocator.Error!void {
    var interface = try Self.init(gpa);
    defer interface.deinit(gpa);
    const name = try interface.idents.insert(gpa, Ident.for_text("published"));
    const hash: base.ModuleIdentity.Hash = @splat(7);
    try interface.identity_displays.ensureUnusedCapacity(gpa, 1);
    interface.self_identity = .some(@fromBackingInt(try interface.identities.insert(gpa, &hash)));
    _ = interface.identity_displays.appendAssumeCapacity(name);
    const empty_record = try interface.types.freshFromContent(.{ .structure = .empty_record });
    const elems = try interface.types.appendVars(&.{ empty_record, empty_record });
    const tuple = try interface.types.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = elems } } });
    _ = try interface.roots.append(gpa, .{ .node = 3, .type_var = @backingInt(empty_record) });
    _ = try interface.roots.append(gpa, .{ .node = 9, .type_var = @backingInt(tuple) });
    _ = try interface.requirement_identities.append(gpa, tuple);
    _ = try interface.requirement_identity_ranges.append(gpa, .{ .start = 0, .len = 1 });

    try interface.types.canonicalizeAndSeal(&interface.idents, 0, &interface);
    try interface.pack(gpa);

    const read = interface.types.resolveVar(interface.varOf(9)).desc.content.structure.tuple;
    const read_elems = interface.types.sliceVars(read.elems);
    std.debug.assert(read_elems.len == 2);
    for (read_elems) |elem| std.debug.assert(interface.types.resolveVar(elem).desc.content.structure == .empty_record);
    std.debug.assert(interface.types.resolveVar(interface.varOf(3)).desc.content.structure == .empty_record);
    std.debug.assert(interface.types.resolveVar(interface.requirementIdentities(0)[0]).var_ == interface.types.resolveVar(interface.varOf(9)).var_);
    std.debug.assert(interface.codecRequirementsOf(9).len == 0);
    std.debug.assert(std.mem.eql(u8, interface.idents.getText(interface.identity_displays.items()[0]), "published"));
    std.debug.assert(base.ModuleIdentity.eql(interface.identityHash(interface.self_identity.get().?), &hash));
}

test "a packed interface reads back what was published, and releases everything when allocation fails" {
    try std.testing.checkAllAllocationFailures(std.testing.allocator, testPackedInterface, .{});
}

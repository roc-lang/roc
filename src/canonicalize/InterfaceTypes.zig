//! The types a module's importers read while they check: a self-contained copy
//! of every type the module's checking interface publishes, with the names
//! those types refer to. Importers reach a published type by the source node
//! that owns it, and never read the module's own solver store.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const types_mod = @import("types");

const Allocator = std.mem.Allocator;
const CompactWriter = collections.CompactWriter;
const Ident = base.Ident;
const Var = types_mod.Var;
const CodecRequirement = @import("ModuleEnv.zig").BindingSchemeCodecRequirement;

const Self = @This();

/// The published type of one source node.
pub const Root = extern struct {
    node: u32,
    type_var: u32,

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

types: types_mod.Store,
idents: Ident.Store,
identities: base.SerialStringInterner,
/// One display identifier per identity. Diagnostics only.
identity_displays: collections.SafeList(Ident.Idx),
self_identity: collections.OptionalId(base.ModuleIdentity.Idx),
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

/// The variable in `types` that holds the published type of `node`. Asking for
/// a node the producer did not publish is a compiler bug.
pub fn varOf(self: *const Self, node: u32) Var {
    const roots = self.roots.items();
    const index = std.sort.binarySearch(Root, roots, node, struct {
        fn order(wanted: u32, root: Root) std.math.Order {
            return std.math.order(wanted, root.node);
        }
    }.order) orelse base.invariant("an importer read the type of node {d}, which its producer did not publish", .{node});
    return @fromBackingInt(roots[index].type_var);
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
    idents: Ident.Store.Serialized,
    identities: base.SerialStringInterner.Serialized,
    identity_displays: collections.SafeList(Ident.Idx).Serialized,
    roots: Root.SafeList.Serialized,
    codec_requirements: CodecRequirement.SafeList.Serialized,
    requirement_identities: collections.SafeList(Var).Serialized,
    requirement_identity_ranges: IdentityRange.SafeList.Serialized,
    self_identity: u32,
    _padding: u32 = 0,

    pub fn serialize(self: *Serialized, value: *const Self, allocator: Allocator, writer: *CompactWriter) Allocator.Error!void {
        try self.types.serialize(&value.types, allocator, writer);
        try self.idents.serialize(&value.idents, allocator, writer);
        try self.identities.serialize(&value.identities, allocator, writer);
        try self.identity_displays.serialize(&value.identity_displays, allocator, writer);
        try self.roots.serialize(&value.roots, allocator, writer);
        try self.codec_requirements.serialize(&value.codec_requirements, allocator, writer);
        try self.requirement_identities.serialize(&value.requirement_identities, allocator, writer);
        try self.requirement_identity_ranges.serialize(&value.requirement_identity_ranges, allocator, writer);
        self.self_identity = @backingInt(value.self_identity);
        self._padding = 0;
    }

    pub fn deserializeInto(self: *const Serialized, address: usize, gpa: Allocator, access: types_mod.LoadedAccess) Self {
        return .{
            .types = self.types.deserializeInto(address, gpa, access),
            .idents = self.idents.deserializeInto(address),
            .identities = self.identities.deserialize(address),
            .identity_displays = self.identity_displays.deserializeInto(address),
            .roots = self.roots.deserializeInto(address),
            .codec_requirements = self.codec_requirements.deserializeInto(address),
            .requirement_identities = self.requirement_identities.deserializeInto(address),
            .requirement_identity_ranges = self.requirement_identity_ranges.deserializeInto(address),
            .self_identity = @fromBackingInt(self.self_identity),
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

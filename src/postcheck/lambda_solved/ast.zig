//! Lambda Solved IR.

const std = @import("std");
const collections = @import("collections");
const Common = @import("../common.zig");
const Lifted = @import("../monotype_lifted/ast.zig");
const Type = @import("type.zig");
const Instances = @import("instances.zig");

/// Identifier for an expression type entry.
pub const ExprId = enum(u32) { _ };
/// Identifier for a solved function definition.
pub const DefId = enum(u32) { _ };

/// Lambda Solved function definition.
pub const Def = struct {
    symbol: Common.Symbol,
    ty: Type.TypeVarId,
    body: FnBody,
};

/// Body availability for a Lambda Solved function definition.
pub const FnBody = union(enum) {
    roc: Lifted.ExprId,
    hosted,
};

/// Runtime layout requested for a checked data value.
pub const LayoutRequest = struct {
    checked_type: @import("check").CheckedModule.CheckedTypeId,
    ty: Type.TypeVarId,
    fn_id: ?Lifted.FnId = null,
    const_locator: ?@import("check").CheckedModule.ConstLocator = null,
};

/// Runtime schema requested for a named runtime value shape.
pub const RuntimeSchemaRequest = struct {
    def: @import("../monotype/type.zig").TypeDef,
    ty: Type.TypeVarId,
};

/// One instantiation of a binding group, or a chain of them. The first
/// `group count` rows are the groups' identity instantiations.
///
/// A base instantiation is made at one reference to a function of a
/// generalized group. A chain reads a base instantiation made in a
/// generalized group's own types through an instantiation of that group:
/// its `head` is the innermost base and its `outer` is the rest. Chains are
/// interned, so two readings through the same bases are one row.
pub const Instantiation = struct {
    /// The group whose scheme this instantiates: its head's group.
    group: u32,
    /// The function whose body holds the reference the outermost base was
    /// made for; null for an identity instantiation.
    context: ?Lifted.FnId,
    /// The innermost base instantiation: this row itself for a base or an
    /// identity instantiation.
    head: Type.InstId,
    /// The rest of the chain, absent for a base or an identity
    /// instantiation.
    outer: collections.OptionalU32 = .none,
    /// How many base instantiations the chain holds; zero for an identity
    /// instantiation.
    len: u32,
    /// The outermost base instantiation.
    family: Type.InstId,
    /// The group whose types hold this row's images: the group that was
    /// being solved when the outermost base was made.
    home: u32,
    /// The newest of this row's images in `Polymorphism.entries`, plus one.
    last_entry: u32 = 0,
    /// For the rows of one family, newest first: the next row, plus one. A
    /// base's `family_rows` starts the list.
    next_in_family: u32 = 0,
    family_rows: u32 = 0,
};

/// One image of one instantiation: `image` stands for `node` read through
/// the instantiation.
pub const ImageEntry = struct {
    node: Type.TypeVarId,
    image: Type.TypeVarId,
    /// The instantiation's next older entry, plus one.
    next: u32,
};

/// One chain a scheme node has an expanded or related image under, in a
/// generalized group's types.
pub const RelatedPrefix = struct {
    chain: Type.InstId,
    /// The next entry for the same node and innermost base, plus one.
    next: u32,
};

/// A binding group's scheme: the nodes of its function types that every
/// reference reads through its instantiation (design.md "Lambda Set
/// Generalization"). Empty for a monomorphic group, whose references unify
/// with its types directly.
pub const Scheme = struct {
    /// `Polymorphism.scheme_nodes[nodes_start..][0..nodes_len]`.
    nodes_start: u32 = 0,
    nodes_len: u32 = 0,
    /// `Polymorphism.fn_roots[fn_roots_start..][0..group size]`: the scheme
    /// position of each group function's type, in group order.
    fn_roots_start: u32 = 0,

    pub fn isGeneric(self: Scheme) bool {
        return self.nodes_len != 0;
    }
};

/// The generalization Lambda Solving produced, which instance discovery
/// (`instances.zig`) reads.
pub const Polymorphism = struct {
    /// One scheme per binding group, in group order.
    schemes: std.ArrayList(Scheme) = .empty,
    scheme_nodes: std.ArrayList(Type.TypeVarId) = .empty,
    /// Per binding group: the scheme position of each scheme node.
    scheme_positions: std.ArrayList(collections.DenseMapUnmanaged(Type.TypeVarId, u32)) = .empty,
    fn_roots: std.ArrayList(u32) = .empty,
    instantiations: std.ArrayList(Instantiation) = .empty,
    /// Every chain by its head and the rest of it.
    chains: std.AutoHashMapUnmanaged(u64, Type.InstId) = .empty,
    /// The image of a scheme node under an instantiation, for every image
    /// made so far.
    images: std.AutoHashMapUnmanaged(u64, Type.TypeVarId) = .empty,
    entries: std.ArrayList(ImageEntry) = .empty,
    /// By scheme node and innermost base: the chains living in generalized
    /// groups' types under which the node's image was expanded or related
    /// when its group was generalized. A longer chain reads the node through
    /// that image instead of through the node.
    related: std.AutoHashMapUnmanaged(u64, u32) = .empty,
    related_prefixes: std.ArrayList(RelatedPrefix) = .empty,
    /// One capture span per original span per instantiation, so every copy
    /// of one member carries one span.
    capture_spans: std.AutoHashMapUnmanaged(u64, Type.Span) = .empty,
    /// The instantiation each reference to a function of a generalized group
    /// (`fn_ref` or direct `call_proc`) was solved at.
    expr_insts: collections.DenseMapUnmanaged(Lifted.ExprId, Type.InstId) = .empty,
    /// The binding group of each lifted function.
    fn_groups: std.ArrayList(u32) = .empty,

    pub fn deinit(self: *Polymorphism, allocator: std.mem.Allocator) void {
        self.fn_groups.deinit(allocator);
        self.expr_insts.deinit(allocator);
        self.capture_spans.deinit(allocator);
        self.related_prefixes.deinit(allocator);
        self.related.deinit(allocator);
        self.entries.deinit(allocator);
        self.images.deinit(allocator);
        self.chains.deinit(allocator);
        self.instantiations.deinit(allocator);
        self.fn_roots.deinit(allocator);
        for (self.scheme_positions.items) |*positions| positions.deinit(allocator);
        self.scheme_positions.deinit(allocator);
        self.scheme_nodes.deinit(allocator);
        self.schemes.deinit(allocator);
    }

    pub fn identity(group: u32) Type.InstId {
        return @fromBackingInt(group);
    }

    pub fn isIdentity(self: *const Polymorphism, inst: Type.InstId) bool {
        return @backingInt(inst) < self.schemes.items.len;
    }

    pub fn schemeNodes(self: *const Polymorphism, scheme: Scheme) []const Type.TypeVarId {
        return self.scheme_nodes.items[scheme.nodes_start..][0..scheme.nodes_len];
    }

    pub fn row(self: *const Polymorphism, inst: Type.InstId) Instantiation {
        return self.instantiations.items[@backingInt(inst)];
    }

    /// The rest of `inst`'s chain past its head.
    pub fn outer(self: *const Polymorphism, inst: Type.InstId) ?Type.InstId {
        const rest = self.row(inst).outer.get() orelse return null;
        return @fromBackingInt(rest);
    }

    pub fn pairKey(high: u32, low: u32) u64 {
        return (@as(u64, high) << 32) | low;
    }

    /// The image of `node` under `inst`, if one was made.
    pub fn image(self: *const Polymorphism, inst: Type.InstId, node: Type.TypeVarId) ?Type.TypeVarId {
        return self.images.get(pairKey(@backingInt(inst), @backingInt(node)));
    }

    /// Whether `prefix`'s bases are the first bases of `chain`.
    pub fn isPrefix(self: *const Polymorphism, prefix: Type.InstId, chain: Type.InstId) bool {
        var left: ?Type.InstId = prefix;
        var right: ?Type.InstId = chain;
        while (left) |l| {
            const r = right orelse return false;
            if (self.row(l).head != self.row(r).head) return false;
            left = self.outer(l);
            right = self.outer(r);
        }
        return true;
    }

    /// `chain` without its first `count` bases; null when none are left.
    pub fn suffix(self: *const Polymorphism, chain: Type.InstId, count: u32) ?Type.InstId {
        var current: ?Type.InstId = chain;
        for (0..count) |_| current = self.outer(current.?);
        return current;
    }

    /// The image `node`, read through the chain `chain`, is read through
    /// instead: the image of `node` under the shortest proper prefix of
    /// `chain` that was expanded or related in a generalized group's types,
    /// and how many bases that prefix holds.
    pub fn relatedPrefix(self: *const Polymorphism, types: *const Type.Store, node: Type.TypeVarId, chain: Type.InstId) ?struct { image: Type.TypeVarId, len: u32 } {
        var next = self.related.get(pairKey(@backingInt(node), @backingInt(self.row(chain).head))) orelse return null;
        const chain_len = self.row(chain).len;
        var best: ?Type.InstId = null;
        while (next != 0) {
            const item = self.related_prefixes.items[next - 1];
            next = item.next;
            const len = self.row(item.chain).len;
            if (len >= chain_len) continue;
            if (best) |found| if (self.row(found).len <= len) continue;
            if (self.isPrefix(item.chain, chain)) best = item.chain;
        }
        const prefix = best orelse return null;
        return .{ .image = types.root(self.image(prefix, node).?), .len = self.row(prefix).len };
    }
};

/// Read-only Lambda Solved program view.
pub const ProgramView = struct {
    lifted: Lifted.ProgramView,
    types: Type.Store.View,
    defs: []const Def,
    local_tys: []const Type.TypeVarId,
    expr_tys: []const Type.TypeVarId,
    pat_tys: []const Type.TypeVarId,
    fn_tys: []const Type.TypeVarId,
    layout_requests: []const LayoutRequest,
    runtime_schema_requests: []const RuntimeSchemaRequest,
    binding_groups: Lifted.BindingGroups,
};

/// Lambda Solved program plus the solved type store.
pub const Program = struct {
    allocator: std.mem.Allocator,
    lifted: Lifted.Program,
    types: Type.Store,
    defs: std.ArrayList(Def),
    local_tys: std.ArrayList(Type.TypeVarId),
    expr_tys: std.ArrayList(Type.TypeVarId),
    pat_tys: std.ArrayList(Type.TypeVarId),
    fn_tys: std.ArrayList(Type.TypeVarId),
    layout_requests: std.ArrayList(LayoutRequest),
    runtime_schema_requests: std.ArrayList(RuntimeSchemaRequest),
    /// The lifted program's binding groups, callee-first, in the order the
    /// solver solved them (`Lifted.Program.bindingGroups`).
    binding_groups: Lifted.BindingGroups = .empty,
    /// Schemes and instantiations.
    poly: Polymorphism = .{},
    /// Which instantiations of each generalized group are one instance
    /// (`instances.zig`), computed by the solver's last step.
    instances: Instances.Table = .{},

    pub fn init(allocator: std.mem.Allocator, lifted: Lifted.Program) Program {
        return .{
            .allocator = allocator,
            .lifted = lifted,
            .types = Type.Store.init(allocator),
            .defs = .empty,
            .local_tys = .empty,
            .expr_tys = .empty,
            .pat_tys = .empty,
            .fn_tys = .empty,
            .layout_requests = .empty,
            .runtime_schema_requests = .empty,
        };
    }

    pub fn deinit(self: *Program) void {
        self.instances.deinit(self.allocator);
        self.poly.deinit(self.allocator);
        self.binding_groups.deinit(self.allocator);
        self.runtime_schema_requests.deinit(self.allocator);
        self.layout_requests.deinit(self.allocator);
        self.fn_tys.deinit(self.allocator);
        self.pat_tys.deinit(self.allocator);
        self.expr_tys.deinit(self.allocator);
        self.local_tys.deinit(self.allocator);
        self.defs.deinit(self.allocator);
        self.types.deinit();
        self.lifted.deinit();
    }

    /// Drop every solved type and table, keeping the lifted program and its
    /// binding groups, so the program can be solved again from the start.
    pub fn resetSolution(self: *Program) void {
        self.types.deinit();
        self.types = Type.Store.init(self.allocator);
        self.defs.clearRetainingCapacity();
        self.local_tys.clearRetainingCapacity();
        self.expr_tys.clearRetainingCapacity();
        self.pat_tys.clearRetainingCapacity();
        self.fn_tys.clearRetainingCapacity();
        self.layout_requests.clearRetainingCapacity();
        self.runtime_schema_requests.clearRetainingCapacity();
        self.poly.deinit(self.allocator);
        self.poly = .{};
        self.instances.deinit(self.allocator);
    }

    pub fn view(self: *const Program) ProgramView {
        return .{
            .lifted = self.lifted.view(),
            .types = self.types.view(),
            .defs = self.defs.items,
            .local_tys = self.local_tys.items,
            .expr_tys = self.expr_tys.items,
            .pat_tys = self.pat_tys.items,
            .fn_tys = self.fn_tys.items,
            .layout_requests = self.layout_requests.items,
            .runtime_schema_requests = self.runtime_schema_requests.items,
            .binding_groups = self.binding_groups,
        };
    }
};

test "lambda solved ast declarations are referenced" {
    std.testing.refAllDecls(@This());
}

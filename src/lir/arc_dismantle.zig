//! Field takes from dying aggregates.
//!
//! A payload read pays a retain whenever its result must be owned, because
//! the container keeps its stored unit. When the container itself is about
//! to die, that retain is the difference between mutating in place and
//! copying: the read result carries count 2 into the mutation's runtime
//! uniqueness check. This analysis finds containers whose whole life is
//! being read field-by-field and then dying, and marks their consuming
//! reads as takes: the read consumes the container's stored unit for that
//! field, and the container is dismantled instead of released whole.
//!
//! Like precise lifetimes, take solving is order-sensitive, so it runs in
//! the ARC stage against the solved binding modes rather than inside the
//! mode fixpoint. It is deliberately demand-driven: a local that cannot
//! benefit—wrong layout shape, borrowed, or non-operand whole uses—
//! contributes nothing beyond its visit in one linear statement scan, and
//! per-candidate tables exist only for locals that pass the layout gate.
//! The rules are specified in design.md's "Field Takes From Dying
//! Aggregates".

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const arc_sig = @import("arc_sig.zig");
const arc_solve = @import("arc_solve.zig");
const body_clone = @import("body_clone.zig");
const arc_read_slots = @import("arc_read_slots.zig");
const TaskExecutor = base.post_check_task_executor;

const LIR = core.LIR;
const LirStore = core.LirStore;
const DynOps = core.DynOps;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;

/// Allocation errors returned while solving field takes.
pub const Error = std.mem.Allocator.Error;

const OptionalU32 = collections.OptionalU32;

/// A store-sized column of optional raw indices on fresh zero pages. Its
/// rows are written for a small subset of the domain and probed one at a
/// time, so pages no row was written on are never resident.
const SparseIndexColumn = collections.zeroed_pages.SparseSlice(OptionalU32);

/// A store-sized column of optional raw indices in an ordinary allocation,
/// cleared to absent. For columns whose writes reach most of their pages or
/// whose readers scan every row, where fresh pages would cost a fault per
/// page on top of the same work.
fn denseIndexColumn(gpa: Allocator, len: usize) Error![]OptionalU32 {
    const column = try gpa.alloc(OptionalU32, len);
    @memset(column, .none);
    return column;
}

/// Compact description of an aggregate projection whose result may carry a
/// stored ownership unit out of its source: the projection form and its
/// semantic field or tag indices. It has no padding, so its bytes hash
/// directly.
pub const Projection = extern struct {
    kind: Kind,
    /// The field index of a `.field` projection, or the variant index of a tag
    /// payload projection.
    first: u32,
    /// The payload index within the variant of a `.tag_payload` projection.
    second: u32,

    pub const Kind = enum(u32) {
        none,
        field,
        tag_payload,
        tag_payload_struct,
    };

    pub const none: Projection = .{ .kind = .none, .first = 0, .second = 0 };

    pub fn eql(a: Projection, b: Projection) bool {
        return a.kind == b.kind and a.first == b.first and a.second == b.second;
    }

    pub fn isNone(self: Projection) bool {
        return self.kind == .none;
    }
};

/// Encodes the ownership-relevant shape of a reference projection, or null
/// when the operation does not select aggregate storage.
pub fn encodeProjection(op: LIR.RefOp) ?Projection {
    return switch (op.kind) {
        .field => .{ .kind = .field, .first = op.index, .second = 0 },
        .tag_payload => .{ .kind = .tag_payload, .first = op.variant_index, .second = op.index },
        .tag_payload_struct => .{ .kind = .tag_payload_struct, .first = op.variant_index, .second = 0 },
        .local, .discriminant, .list_reinterpret, .nominal => null,
    };
}

/// A product's checked ownership structure, independent of its byte offsets.
/// Concrete products use their committed layout; dynamic products use the
/// field layouts/descriptors explicitly supplied by lowering.
pub const ProductFields = struct {
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    layout_idx: layout_mod.Idx,
    shape: ?LIR.ProductShape,

    pub const Field = struct {
        index: u32,
        layout: layout_mod.Idx,
        is_padding: bool = false,
        desc: ?LIR.LocalId = null,
        /// The field's stored slot can be a recursion box (`ProductShape.boxable`).
        boxable: bool = false,
    };

    pub fn of(store: *const LirStore, layouts: *const layout_mod.Store, local: LIR.LocalId) ?ProductFields {
        const value = store.getLocal(local);
        if (value.product != .none) return .{ .store = store, .layouts = layouts, .layout_idx = value.layout_idx, .shape = store.stmtRow(value.product) };
        if (layouts.getLayout(value.layout_idx).tag != .struct_) return null;
        return .{ .store = store, .layouts = layouts, .layout_idx = value.layout_idx, .shape = null };
    }

    pub fn len(self: ProductFields) u32 {
        return if (self.shape) |shape| shape.layouts.len else @intCast(self.layouts.getStructInfo(self.layouts.getLayout(self.layout_idx)).fields.len);
    }

    pub fn at(self: ProductFields, index: u32) Field {
        if (self.shape) |shape| return .{
            .index = index,
            .layout = @fromBackingInt(@intCast(GuardedList.at(self.store.getU32Span(shape.layouts), index))),
            .desc = GuardedList.at(self.store.getLocalSpan(shape.descriptors), index),
            .boxable = shape.boxable.len != 0 and GuardedList.at(self.store.getU32Span(shape.boxable), index) != 0,
        };
        const field = self.layouts.getStructInfo(self.layouts.getLayout(self.layout_idx)).fields.get(index);
        return .{ .index = field.index, .layout = field.layout, .is_padding = field.is_padding };
    }

    pub fn slotBase(self: ProductFields, index: u32) u32 {
        if (self.shape == null) return self.layouts.ownershipSlotBase(self.layout_idx, index);
        return GuardedList.at(self.store.getU32Span(self.shape.?.slots), index);
    }

    /// The first slot of the field at `position`, as `at` numbers fields.
    pub fn slotBaseAt(self: ProductFields, position: u32) u32 {
        if (self.shape == null) return self.layouts.ownershipSlotBaseAt(self.layout_idx, position);
        return GuardedList.at(self.store.getU32Span(self.shape.?.slots), position);
    }

    pub fn slotCount(self: ProductFields) u32 {
        if (self.shape == null) return self.layouts.ownershipSlotCount(self.layout_idx);
        return GuardedList.at(self.store.getU32Span(self.shape.?.slots), self.len());
    }

    pub fn appendRcSlots(self: ProductFields, gpa: Allocator, out: *std.ArrayList(layout_mod.Store.RcSlot)) Allocator.Error!void {
        if (self.shape == null) return self.layouts.appendRcSlots(gpa, self.layout_idx, 0, out);
        for (0..self.len()) |i| {
            const field = self.at(@intCast(i));
            const physical = self.layouts.getLayout(field.layout);
            if (!self.layouts.layoutContainsRefcounted(physical)) continue;
            const first = self.slotBaseAt(@intCast(i));
            if (physical.tag == .struct_) {
                try self.layouts.appendRcSlots(gpa, field.layout, first, out);
            } else try out.append(gpa, .{ .slot = first, .layout = field.layout });
        }
    }
};

fn structFieldBySemanticIndex(layouts: *const layout_mod.Store, struct_layout: layout_mod.Layout, field_idx: u32) ?layout_mod.StructField {
    const info = layouts.getStructInfo(struct_layout);
    for (0..info.fields.len) |index| {
        const field = info.fields.get(@intCast(index));
        if (field.index == field_idx) return field;
    }
    return null;
}

fn structHasOneRcField(layouts: *const layout_mod.Store, struct_layout: layout_mod.Layout, field_idx: u32) bool {
    const info = layouts.getStructInfo(struct_layout);
    var only_field: ?u32 = null;
    for (0..info.fields.len) |index| {
        const field = info.fields.get(@intCast(index));
        if (!layouts.layoutContainsRefcounted(layouts.getLayout(field.layout))) continue;
        if (only_field != null) return false;
        only_field = field.index;
    }
    return only_field != null and only_field.? == field_idx;
}

/// Whether this projection covers every refcounted byte owned by the source's
/// active aggregate shape. Moving such a projection transfers the source's
/// one ownership unit without a retain or a residual release. For a tag union,
/// the payload read itself proves which variant is active on that path; other
/// variants remain ordinary whole releases on their own paths.
pub fn projectionOwnsAllRc(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    source: LIR.LocalId,
    target: LIR.LocalId,
    projection: Projection,
) bool {
    const source_layout_idx = store.getLocal(source).layout_idx;
    const target_layout_idx = store.getLocal(target).layout_idx;
    const source_layout = layouts.getLayout(source_layout_idx);
    switch (projection.kind) {
        .field => {
            if (store.getLocal(source).product != .none) {
                const fields = ProductFields.of(store, layouts, source).?;
                var rc_count: u32 = 0;
                var selected = false;
                for (0..fields.len()) |i| {
                    const field = fields.at(@intCast(i));
                    if (!layouts.layoutContainsRefcounted(layouts.getLayout(field.layout))) continue;
                    rc_count += 1;
                    // A boxable field's value is not its whole slot: the
                    // slot can hold a recursion box, which only a stamped
                    // take releases.
                    if (field.index == projection.first and field.layout == target_layout_idx and !field.boxable) selected = true;
                }
                return selected and rc_count == 1;
            }
            if (source_layout.tag != .struct_) return false;
            const field_idx = projection.first;
            const field = structFieldBySemanticIndex(layouts, source_layout, field_idx) orelse return false;
            return field.layout == target_layout_idx and
                layouts.layoutContainsRefcounted(layouts.getLayout(field.layout)) and
                structHasOneRcField(layouts, source_layout, field_idx);
        },
        .tag_payload, .tag_payload_struct => {
            // A dynamic tag union is read through `tag_payload_struct` only
            // for a tag with exactly one payload, so the read holds every
            // refcounted byte of the active variant whatever its descriptor
            // says (design.md "Resources Over Layouts").
            if (source_layout.tag == .dynamic) {
                return projection.kind == .tag_payload_struct and
                    layouts.layoutContainsRefcounted(layouts.getLayout(target_layout_idx));
            }
            if (source_layout.tag != .tag_union) return false;
            const info = layouts.getTagUnionInfo(source_layout);
            const variant_index = projection.first;
            if (variant_index >= info.variants.len) return false;
            const payload_layout_idx = info.variants.get(variant_index).payload_layout;
            const payload_layout = layouts.getLayout(payload_layout_idx);
            if (projection.kind == .tag_payload_struct) {
                return payload_layout_idx == target_layout_idx and
                    layouts.layoutContainsRefcounted(payload_layout);
            }
            const payload_idx = projection.second;
            if (payload_layout.tag == .struct_) {
                const field = structFieldBySemanticIndex(layouts, payload_layout, payload_idx) orelse return false;
                return field.layout == target_layout_idx and
                    layouts.layoutContainsRefcounted(layouts.getLayout(field.layout)) and
                    structHasOneRcField(layouts, payload_layout, payload_idx);
            }
            return payload_idx == 0 and payload_layout_idx == target_layout_idx and
                layouts.layoutContainsRefcounted(payload_layout);
        },
        .none => return false,
    }
}

/// One variant a tag-union container dismantles through. Its fields are those
/// of the payload struct `view`, and its slots and pieces follow those of the
/// variants before it in the container's one numbering. A value has one active
/// variant, so the pieces of every other one stand for nothing it holds: a
/// residual release reads the discriminant and releases only what remains of
/// the active one.
pub const PayloadView = struct {
    /// The first struct the variant's payload was read into.
    view: LIR.LocalId,
    /// The others it was read into, which name the same stored units.
    rereads: []const LIR.LocalId,
    variant_index: u32,
    tag_discriminant: u32,
    /// Where the payload's slots start among the container's.
    slot_base: u32,
    /// The bits of the payload's pieces.
    piece_mask: u64,
    /// Every path that takes a field of the variant assigned `view` first:
    /// nothing else reads the payload, and no other variant is taken apart.
    view_assigned: bool,
};

/// A contiguous range of a struct's ownership slots (see
/// `layout.Store.ownershipSlotCount`).
pub const SlotRange = struct {
    first: u32,
    count: u32,

    pub fn end(self: SlotRange) u32 {
        return self.first + self.count;
    }

    pub fn contains(self: SlotRange, slot: u32) bool {
        return slot >= self.first and slot < self.end();
    }

    /// Its slots below 64 as a mask.
    pub fn mask(self: SlotRange) u64 {
        if (self.count == 0 or self.first >= 64) return 0;
        const width = @min(self.count, 64 - self.first);
        return arc_read_slots.allSlots(width) << @intCast(self.first);
    }
};

/// Committed field-place domain for one dismantlable container. Its places
/// are pieces: the maximal ranges of its ownership slots between the bounds
/// of the ranges its reads address, each holding refcounted slots. Mask bit
/// `i` is `pieces[i]`, so every read takes or observes whole pieces, and
/// slots no read separates share one piece. Residual ownership is path
/// state in ARC, not a global property of this descriptor.
pub const Container = struct {
    /// The container's own layout.
    layout_idx: layout_mod.Idx,
    pieces: []const SlotRange,
    /// The pieces the container holds when it is defined: every one, except
    /// that a parameter arrives without the pieces its procedure never reads
    /// (design.md "Borrowed Read Slots").
    full_mask: u64,
    /// For a parameter, the ranges of several pieces that some read or operand
    /// takes in one move. Such a move needs every piece of its range held.
    moved_ranges: []const SlotRange = &.{},
    /// The variants a tag-union container dismantles through, whose payloads
    /// its slots are. Empty for any other container.
    payload_views: []const PayloadView = &.{},

    /// The variant whose payload was read into `view`.
    pub fn payloadOf(self: Container, view: LIR.LocalId) ?PayloadView {
        for (self.payload_views) |payload| {
            if (payload.view == view or std.mem.findScalar(LIR.LocalId, payload.rereads, view) != null) return payload;
        }
        return null;
    }

    /// Every piece, held at the definition or not.
    pub fn everyPiece(self: Container) u64 {
        return arc_read_slots.allSlots(@intCast(self.pieces.len));
    }

    /// The mask bit of the piece holding `slot`, if one does.
    pub fn pieceOf(self: Container, slot: u32) ?u6 {
        var low: usize = 0;
        var high: usize = self.pieces.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            if (self.pieces[mid].end() <= slot) low = mid + 1 else high = mid;
        }
        if (low == self.pieces.len or !self.pieces[low].contains(slot)) return null;
        return @intCast(low);
    }
};

/// Exact resource-place transfer performed by one field read: the ownership
/// slots of `root` the read's result carries away.
pub const Take = struct {
    root: LIR.LocalId,
    field_mask: u64,
};

/// A borrowed struct read out of a dismantlable container. It holds no unit:
/// its field reads are reads of the container's slots starting at `base`,
/// and its representation names slots the container may already have given
/// away, which ARC records on its definition as a residual shell.
pub const View = struct {
    root: LIR.LocalId,
    base: u32,
    /// The innermost view, this one or one enclosing it, whose definition
    /// takes its slots out of its container. In an emission where that take
    /// applies, the holder owns those slots: this view is then a view of the
    /// holder's own container from `holder_base`, or no view at all when it
    /// is the holder or the holder does not dismantle.
    holder: ?LIR.LocalId = null,
    holder_base: u32 = 0,
    /// This local is the holder itself or a borrowed alias of it.
    is_holder: bool = false,
};

/// One direct-call argument whose owned unit came from an exact aggregate
/// field place. The callee's declared outcome convention may return that
/// unit to this place on selected result edges.
pub const CallArg = struct {
    stmt: LIR.CFStmtId,
    position: u8,
};

/// Exact aggregate field place and result refinement that can restore it.
pub const FieldRestitutionArg = struct {
    place: Take,
    projection: LIR.CFStmtId,
    refinement: LIR.CFStmtId,
};

/// Where a container's dead fields are released: right after a statement,
/// or where a successor of a control split begins.
pub const FieldDeathPoint = struct {
    stmt: LIR.CFStmtId,
    edge: Edge,

    pub const Edge = enum(u8) { after, entry };
};

/// A move of a container, or of one struct field of it, that leaves the
/// container read again afterwards.
pub const MoveSite = struct {
    root: LIR.LocalId,
    /// The container's fields the move gives up: those it covers that nothing
    /// observes after the statement.
    field_mask: u64,
    /// Set when the moved value is a struct read out of the container.
    part: ?Part = null,

    pub const Part = struct {
        /// The container's fields the moved struct holds.
        mask: u64,
        /// The container slot where the moved struct's slots start.
        base: u32,
    };
};

/// Per-procedure dismantling decisions consumed while emitting ARC operations.
pub const Dismantles = struct {
    arena: base.SingleThreadArena,
    /// `assign_ref .field` statements whose reads consume the container's
    /// stored unit; emission skips their retain.
    takes: collections.DenseMap(LIR.CFStmtId, Take),
    /// Dismantlable containers and their committed field-place domains.
    containers: collections.DenseMap(LIR.LocalId, Container),
    /// Takes on containers that are proc parameters solved borrowed: valid
    /// only in emissions where the demand vector overrides the parameter to
    /// owned (mode-specialized variants). The value is the parameter local,
    /// so emission can check the override for the current variant.
    owned_only_takes: collections.DenseMap(LIR.CFStmtId, Take),
    /// Containers behind `owned_only_takes`, keyed by the container local:
    /// the parameter itself, or a projection binding whose takes that
    /// parameter's owned override activates.
    owned_only_containers: collections.DenseMap(LIR.LocalId, Container),
    /// Parameter positions whose owned variant activates an exact field take,
    /// indexed directly by source procedure id.
    owned_only_param_benefits: []arc_sig.ParamMask,
    /// Bindings that hold a stored unit taken from their container: the
    /// owned targets of unconditional field takes, projected containers
    /// solved borrowed whose read moves their root's unit, and views solved
    /// borrowed whose definition takes their whole range.
    take_bindings: []bool,
    /// For a binding solved borrowed whose read moves a unit out of its
    /// container only in an owned-parameter variant (a projected container
    /// moving its parameter root's unit, or a view taking its range out of
    /// such a container), the container root whose owned override activates
    /// that take, which authorizes the binding-mode override; absent means
    /// no override. Few bindings have one, and consumers probe single
    /// locals, so the column lives on fresh zero pages.
    owned_only_binding_roots: SparseIndexColumn,
    /// Consuming operands of borrowed field-read bindings that move the
    /// container's stored field unit at the operand itself, keyed by
    /// statement and argument position. Each is the last observation of its
    /// field on every path. Emission skips the operand's retain and removes
    /// the field from the container's residual mask.
    operand_takes: std.AutoHashMapUnmanaged(CallArg, Take) = .empty,
    /// `operand_takes` on containers solved borrowed, valid only in
    /// emissions whose demand vector overrides the root to owned.
    owned_only_operand_takes: std.AutoHashMapUnmanaged(CallArg, Take) = .empty,
    /// Moves of a container, or of one struct field of it, that is read again
    /// afterwards: a direct-call position, keyed by the call and the argument
    /// position, or an owned binding of the value, keyed by the binding at
    /// position zero. The mask names the moved fields nothing observes after
    /// the statement on any path. Where emission would retain the moved value,
    /// the receiver takes the container's unit of it instead and the container
    /// raises only the moved fields outside the mask, so the receiver holds
    /// the only unit of the masked ones, and the container keeps the rest as
    /// its residual.
    move_sites: std.AutoHashMapUnmanaged(CallArg, MoveSite) = .empty,
    /// Points past which some refcounted field of a container is observed on
    /// no path, while the container is still read afterwards: right after a
    /// statement that observes the container (or defines it), or where a
    /// successor of a control split begins. Each entry's mask names the
    /// container's fields that nothing observes from that point on. Emission
    /// releases the ones the path still holds there, as the field-level form
    /// of the earliest-placement rule, instead of waiting for the
    /// container's last read, which may only read its scalar bytes or other
    /// fields.
    field_deaths: std.AutoHashMapUnmanaged(FieldDeathPoint, []const Take) = .empty,
    /// Exact field-place destinations for outcome-conditioned argument
    /// restitution. Entries exist only when the projection binding has no
    /// operand use other than this call and the call result has the closed,
    /// explicit discriminant refinement accepted by this pass.
    field_restitution_args: std.AutoHashMapUnmanaged(CallArg, FieldRestitutionArg),
    /// Borrowed projection locals that denote the complete refcounted payload
    /// of another local. Moving one of these locals moves the root's unit
    /// directly when that unit is present; otherwise the ordinary retain is
    /// preserved.
    projection_units: collections.DenseMap(LIR.LocalId, LIR.LocalId),
    /// Complete projection reads whose owned target can receive the root's
    /// unit directly. The solve-time transfer still checks path liveness and
    /// keeps the ordinary retain when the root must survive.
    complete_takes: collections.DenseMap(LIR.CFStmtId, LIR.LocalId),
    /// Later complete projections rewritten to explicit aliases of the
    /// dominating projected container that owns their representation.
    projection_aliases: collections.DenseMap(LIR.LocalId, LIR.LocalId),
    /// Views into committed containers, keyed by the view binding: borrowed
    /// struct field reads and borrowed pure aliases of them.
    views: collections.DenseMap(LIR.LocalId, View),

    pub fn deinit(self: *Dismantles) void {
        const gpa = self.arena.child_allocator;
        self.takes.deinit();
        self.containers.deinit();
        self.owned_only_takes.deinit();
        self.owned_only_containers.deinit();
        self.field_restitution_args.deinit(gpa);
        self.operand_takes.deinit(gpa);
        self.owned_only_operand_takes.deinit(gpa);
        self.move_sites.deinit(gpa);
        self.field_deaths.deinit(gpa);
        self.projection_units.deinit();
        self.complete_takes.deinit();
        self.projection_aliases.deinit();
        self.views.deinit();
        self.owned_only_binding_roots.deinit(gpa);
        self.arena.deinit();
    }

    pub fn takeAt(self: *const Dismantles, stmt: LIR.CFStmtId) ?Take {
        return self.takes.get(stmt);
    }

    pub fn ownedOnlyTake(self: *const Dismantles, stmt: LIR.CFStmtId) ?Take {
        return self.owned_only_takes.get(stmt);
    }

    pub fn operandTakeAt(self: *const Dismantles, stmt: LIR.CFStmtId, position: usize) ?Take {
        const position8 = std.math.cast(u8, position) orelse return null;
        return self.operand_takes.get(.{ .stmt = stmt, .position = position8 });
    }

    pub fn ownedOnlyOperandTake(self: *const Dismantles, stmt: LIR.CFStmtId, position: usize) ?Take {
        const position8 = std.math.cast(u8, position) orelse return null;
        return self.owned_only_operand_takes.get(.{ .stmt = stmt, .position = position8 });
    }

    pub fn moveSiteAt(self: *const Dismantles, stmt: LIR.CFStmtId, position: usize) ?MoveSite {
        const position8 = std.math.cast(u8, position) orelse return null;
        return self.move_sites.get(.{ .stmt = stmt, .position = position8 });
    }

    /// The containers whose fields die right after `stmt`.
    pub fn fieldDeathsAfter(self: *const Dismantles, stmt: LIR.CFStmtId) []const Take {
        return self.field_deaths.get(.{ .stmt = stmt, .edge = .after }) orelse &.{};
    }

    /// The containers whose fields die where `stmt` begins a successor of a
    /// control split.
    pub fn fieldDeathsAtEntry(self: *const Dismantles, stmt: LIR.CFStmtId) []const Take {
        return self.field_deaths.get(.{ .stmt = stmt, .edge = .entry }) orelse &.{};
    }

    pub fn containerOf(self: *const Dismantles, local: LIR.LocalId) ?Container {
        return self.containers.get(local);
    }

    pub fn ownedOnlyContainerOf(self: *const Dismantles, local: LIR.LocalId) ?Container {
        return self.owned_only_containers.get(local);
    }

    pub fn ownedOnlyParamBenefits(self: *const Dismantles, proc: LIR.LirProcSpecId) arc_sig.ParamMask {
        const index = @backingInt(proc);
        if (index >= self.owned_only_param_benefits.len) {
            dismantleInvariant("ARC owned-only benefit lookup exceeded the analyzed source-procedure table");
        }
        return self.owned_only_param_benefits[index];
    }

    pub fn ownedOnlyBindingRoot(self: *const Dismantles, local: LIR.LocalId) ?LIR.LocalId {
        const index = @backingInt(local);
        if (index >= self.owned_only_binding_roots.items.len) {
            dismantleInvariant("ARC owned-only binding lookup exceeded the analyzed local table");
        }
        const root = self.owned_only_binding_roots.items[index].get() orelse return null;
        return @fromBackingInt(root);
    }

    pub fn isTakeBinding(self: *const Dismantles, local: LIR.LocalId) bool {
        const index = @backingInt(local);
        if (index >= self.take_bindings.len) {
            dismantleInvariant("ARC take-binding lookup exceeded the analyzed local table");
        }
        return self.take_bindings[index];
    }

    pub fn fieldRestitutionArg(self: *const Dismantles, stmt: LIR.CFStmtId, position: usize) ?FieldRestitutionArg {
        const position8 = std.math.cast(u8, position) orelse return null;
        return self.field_restitution_args.get(.{ .stmt = stmt, .position = position8 });
    }

    pub fn projectionUnitOf(self: *const Dismantles, local: LIR.LocalId) ?LIR.LocalId {
        return self.projection_units.get(local);
    }

    pub fn completeTakeRoot(self: *const Dismantles, stmt: LIR.CFStmtId) ?LIR.LocalId {
        return self.complete_takes.get(stmt);
    }

    pub fn projectionAliasRoot(self: *const Dismantles, local: LIR.LocalId) ?LIR.LocalId {
        return self.projection_aliases.get(local);
    }

    pub fn viewOf(self: *const Dismantles, local: LIR.LocalId) ?View {
        return self.views.get(local);
    }
};

/// The positions of `mask` that `proc`'s base signature can own: borrowed
/// positions that lend no borrowed return and hold no demand hole. A pinned
/// procedure's signature is its ABI and owns nothing more.
fn ownableBaseParams(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    solution: *const arc_solve.Solution,
    proc: LIR.LirProcSpecId,
    mask: arc_sig.ParamMask,
) arc_sig.ParamMask {
    if (solution.isPinnedProc(proc)) return 0;
    const sig = solution.sigOf(proc);
    var ownable = mask & sig.borrowed_params;
    if (sig.ret_mode == .borrowed) ownable &= ~sig.ret_lenders;
    if (ownable == 0) return 0;
    const params = store.getLocalSpan(store.getProcSpecImmediate(proc).args);
    for (0..@min(GuardedList.borrowLen(params), arc_sig.tracked_param_count)) |position| {
        const bit = arc_sig.paramBit(position).?;
        if ((ownable & bit) != 0 and layouts.layoutHoldsHole(store.getLocal(GuardedList.at(params, position)).layout_idx)) ownable &= ~bit;
    }
    return ownable;
}

fn dismantleInvariant(comptime message: []const u8) noreturn {
    base.invariant(message, .{});
}

const State = enum(u8) {
    unknown,
    ineligible,
    candidate,
    /// Borrowed pure same-value alias of a candidate; reads through it
    /// attribute to the root container.
    transparent_alias,
    /// Borrowed struct read out of a candidate, or a borrowed pure alias of
    /// one; reads through it attribute to the root container's slots from
    /// the view's base.
    view,
};

const Read = struct {
    stmt: LIR.CFStmtId,
    target: LIR.LocalId,
    /// The root container's ownership slots the read's result holds.
    slots: SlotRange,
    /// The read defines a view: its result reads the container's slots in
    /// place instead of holding them.
    view: bool = false,
    /// The slot read can be a recursion box (`ProductFields.Field.boxable`),
    /// so its unit leaves the container only by a take at this read, which
    /// releases the box, and never at a later operand.
    boxable: bool = false,
    /// The view the read's source belongs to, absent for a read of the
    /// container itself or of a transparent alias of it.
    through: OptionalU32 = .none,
};

/// A complete field read of a root that dominance canonicalized to an
/// earlier read of the same root and layout. Whether it is a field read of
/// the root or a pure alias of that representative is decided by the
/// representative's plan, so the root defers its classification.
const EquivalencedRead = struct {
    read: Read,
    representative: LIR.LocalId,
};

/// A complete read canonicalized to a dominating representative, linked
/// into that representative's list (`Analysis.projection_alias_heads`).
/// Once the representative holds a committed take, the read is
/// materialized as its alias and reads the stored unit the representative
/// reads, whichever container the read itself is attributed to.
const ProjectionAlias = struct {
    stmt: LIR.CFStmtId,
    target: LIR.LocalId,
    /// The container the read is attributed to: the root its source
    /// resolves to.
    root: LIR.LocalId,
    next: OptionalU32,
};

/// One edge of the solved borrow forest, reversed: a binding borrowed from
/// the local whose list holds the edge.
const BorrowChildEdge = struct { local: u32, next: OptionalU32 };

/// A tag union whose stored units may be taken through its payload views, one
/// for each variant some match reads. Any occurrence of the root other than its
/// definition, a discriminant read, a payload read holding no refcounted data,
/// a borrowed pure alias, a view, an owned read of a variant's complete
/// payload, or an operand-position whole use disqualifies it.
const UnionRoot = struct {
    /// The latest definition, present once `def_count` is nonzero.
    def_stmt: collections.OptionalId(LIR.CFStmtId) = .none,
    def_count: u32 = 0,
    disqualified: bool = false,
    /// The variants read, in the order their first reads were scanned.
    views: std.ArrayList(VariantRead) = .empty,
    /// Statements consuming or observing the union as one value: moved into
    /// an aggregate or a call, returned, join-carried, or bound by an owned
    /// same-value binding. Each observes every slot of the payload view, so
    /// the payload view's dataflow rejects any take that could run before
    /// one, exactly as it does for a struct container's whole uses.
    whole_uses: std.ArrayList(LIR.CFStmtId) = .empty,
    /// Call and low-level results solved borrowed from the union as one
    /// value. Each mention of one, and of every binding borrowed onward from
    /// it, observes every slot of the payload view, exactly as a struct
    /// container's lent results do.
    lent_results: std.ArrayList(LIR.LocalId) = .empty,

    /// The payload struct one variant was first read into. Every other read of
    /// that variant is an alias of it.
    const VariantRead = struct {
        view: u32,
        variant_index: u32,
        tag_discriminant: u32,
        /// The structs it was read into again.
        rereads: std.ArrayList(LIR.LocalId) = .empty,
    };

    fn readOf(self: *const UnionRoot, view: u32) *VariantRead {
        for (self.views.items) |*read| {
            if (read.view == view) return read;
        }
        dismantleInvariant("ARC dismantle payload view was no read of its union");
    }
};

/// The nearest candidate above an access-path read, once a walk has passed
/// the read: `no_candidate` when no candidate lies above it, else the
/// candidate's index plus `first_candidate`.
const CandidateAbove = enum(u32) {
    unknown = 0,
    no_candidate = 1,
    _,

    const first_candidate: u32 = 2;

    fn of(candidate_index: ?u32) CandidateAbove {
        const index = candidate_index orelse return .no_candidate;
        return @fromBackingInt(index + first_candidate);
    }

    /// The candidate of a walked read, or null when none lies above it.
    fn candidate(self: CandidateAbove) ?u32 {
        std.debug.assert(self != .unknown);
        if (self == .no_candidate) return null;
        return @backingInt(self) - first_candidate;
    }
};

/// Depth-first ordering state for solving projection representatives
/// before the roots whose deferred reads they settle.
const OrderMark = enum(u8) {
    unvisited,
    visiting,
    ordered,
};

const Candidate = struct {
    /// The latest definition, present once `def_count` is nonzero.
    def_stmt: collections.OptionalId(LIR.CFStmtId) = .none,
    def_count: u32 = 0,
    join_starts: std.ArrayList(LIR.CFStmtId) = .empty,
    /// For a tag union's payload, what follows each later read of the same
    /// variant.
    reread_starts: std.ArrayList(LIR.CFStmtId) = .empty,
    disqualified: bool = false,
    reads: std.ArrayList(Read) = .empty,
    /// Complete reads canonicalized to a dominating representative. Once the
    /// representative commits a plan they are materialized as its aliases and
    /// belong to its occurrence set; otherwise they rejoin `reads` before
    /// this container's flow runs.
    equivalenced_reads: std.ArrayList(EquivalencedRead) = .empty,
    /// Statements consuming or observing the container as one value—moved
    /// into an aggregate, passed to a call, returned, or join-carried. Takes
    /// stay valid as long as no whole use can run after a take, which the
    /// dataflow checks exactly like a borrow of every field at once.
    whole_uses: std.ArrayList(LIR.CFStmtId) = .empty,
    /// Call and low-level results solved borrowed from the container as one
    /// value: a callee lending a parameter back, a borrowed low-level
    /// result. Such a result may read any of the container's stored units,
    /// so every mention of it, and of anything borrowed onward from it,
    /// observes every field.
    lent_results: std.ArrayList(LIR.LocalId) = .empty,
    /// Definitions of the container's transparent aliases. Each reads the
    /// container's inline representation, so the container is still in use
    /// there even where nothing reads a stored unit through the alias.
    alias_defs: std.ArrayList(LIR.CFStmtId) = .empty,
    /// Length of `reads` as classification left it. Solving appends the
    /// deferred reads whose representatives committed no plan, and truncates
    /// back first, so a recursive call-graph component can solve its
    /// candidates again.
    own_read_count: u32 = 0,
};

const Analysis = struct {
    gpa: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    solution: *const arc_solve.Solution,
    /// Exact ARC emission-resource classification produced before solving.
    /// Dismantling may only claim units that the emitter can release.
    rc_local: []const bool,
    state: []State,
    /// Root container local per transparent alias or view. Written when a
    /// local becomes one and read only for locals whose state says so.
    alias_root: collections.WriteFirstSlice(u32),
    /// First root slot of each view.
    view_base: []u32,
    /// Targets of refcounted reads through a view. Each is a read of the
    /// view's root in its own right, so a borrow forest that does not hold
    /// that root skips it.
    read_through_view: []bool,
    /// The view each view local belongs to: the view a field read defined,
    /// for that read's target and every borrowed alias of it. Written when a
    /// local becomes a view and read only for views.
    view_head: collections.WriteFirstSlice(u32),
    /// For each view's head, the local outside every view that the outermost
    /// enclosing view was read out of. It is the view's root, an alias of it,
    /// or a repeated complete read that stands for it.
    view_source: collections.WriteFirstSlice(u32),
    /// For each view, the view its defining read went through, absent
    /// when that read named the container or a transparent alias of it.
    /// Written when the view is defined and read only for views.
    view_parent: collections.WriteFirstSlice(OptionalU32),
    /// Each view as a container of its own, keyed by the view. A view whose
    /// definition takes its slots out of its container holds them, so its
    /// reads, every read through views nested in it, and its whole uses are
    /// the occurrences of that container, numbered from the view's base.
    view_candidates: std.AutoHashMapUnmanaged(u32, Candidate),
    /// Tag-union root per ownership-complete borrowed payload view, absent
    /// otherwise. Such a view is the struct candidate through which the
    /// union dismantles; its unit is the root's.
    view_root: SparseIndexColumn,
    /// Tag-union locals that may dismantle through a payload view, keyed by
    /// the root local.
    union_roots: std.AutoHashMapUnmanaged(u32, UnionRoot),
    candidates: std.AutoHashMapUnmanaged(u32, Candidate),
    /// Proc parameters. A parameter solved borrowed may still qualify as an
    /// owned-only candidate: mode-specialized variants re-emit it owned.
    is_param: []const bool,
    /// Root ownership unit for a borrowed struct reached through an explicit
    /// chain of ownership-complete projections, absent otherwise.
    projected_root: []const OptionalU32,
    /// For a borrowed local defined by an ownership-complete projection,
    /// the local it projects; absent otherwise. Such a local denotes its
    /// source's whole ownership unit.
    projection_source: []const OptionalU32,
    /// Borrowed payloads read from slots that can be recursion boxes, by
    /// payload local. Empty for a program without dynamic tag unions.
    boxed_payloads: *const BoxedPayloads,
    /// Canonical projected struct binding for repeated complete reads of the
    /// same root and committed layout.
    projected_container: []const OptionalU32,
    /// Join cells with explicit initialization edges. Each edge supplies a
    /// fresh intact container independently of the other incoming values.
    explicit_init_join: []const bool,
    /// Every operand mention of a solved-borrowed refcounted local, grouped
    /// contiguously in reverse discovery order. A binding borrowed through
    /// a candidate's field read observes that field at each of its mentions,
    /// so the take dataflow rejects takes such a mention could follow.
    mention_builder: collections.CsrGroups(u32).Builder,
    mentions: collections.CsrGroups(u32) = .{},
    /// Lenders changed by the current candidate's settled projection plan.
    /// A committed repeated read is a same-value alias, not a second edge
    /// to the container from which the original LIR read it.
    materialized_lenders: std.AutoHashMapUnmanaged(u32, u32) = .empty,
    /// Every complete read canonicalized to a dominating representative,
    /// linked per representative from `projection_alias_heads`. A container
    /// whose borrowed read lends to the representative observes its field
    /// at each of them (see `observeProjectionAliases`).
    projection_aliases: std.ArrayList(ProjectionAlias) = .empty,
    projection_alias_heads: SparseIndexColumn,

    fn deinit(self: *Analysis) void {
        self.materialized_lenders.deinit(self.gpa);
        self.projection_aliases.deinit(self.gpa);
        self.projection_alias_heads.deinit(self.gpa);
        var it = self.candidates.valueIterator();
        while (it.next()) |candidate| {
            candidate.reads.deinit(self.gpa);
            candidate.equivalenced_reads.deinit(self.gpa);
            candidate.join_starts.deinit(self.gpa);
            candidate.reread_starts.deinit(self.gpa);
            candidate.whole_uses.deinit(self.gpa);
            candidate.lent_results.deinit(self.gpa);
            candidate.alias_defs.deinit(self.gpa);
        }
        self.candidates.deinit(self.gpa);
        var view_it = self.view_candidates.valueIterator();
        while (view_it.next()) |candidate| {
            candidate.reads.deinit(self.gpa);
            candidate.equivalenced_reads.deinit(self.gpa);
            candidate.join_starts.deinit(self.gpa);
            candidate.reread_starts.deinit(self.gpa);
            candidate.whole_uses.deinit(self.gpa);
            candidate.lent_results.deinit(self.gpa);
            candidate.alias_defs.deinit(self.gpa);
        }
        self.view_candidates.deinit(self.gpa);
        var union_roots = self.union_roots.valueIterator();
        while (union_roots.next()) |entry| {
            for (entry.views.items) |*read| read.rereads.deinit(self.gpa);
            entry.views.deinit(self.gpa);
            entry.whole_uses.deinit(self.gpa);
            entry.lent_results.deinit(self.gpa);
        }
        self.union_roots.deinit(self.gpa);
        self.view_root.deinit(self.gpa);
        self.alias_root.deinit(self.gpa);
        self.gpa.free(self.view_base);
        self.gpa.free(self.read_through_view);
        self.view_head.deinit(self.gpa);
        self.view_source.deinit(self.gpa);
        self.view_parent.deinit(self.gpa);
        self.mention_builder.deinit(self.gpa);
        self.mentions.deinit(self.gpa);
        self.gpa.free(self.state);
    }

    /// Whether the local's layout and binding shape could ever benefit from
    /// dismantling. Cheap: it reads only the field layouts, and the
    /// full per-candidate work only happens for locals that pass.
    fn passesGate(self: *Analysis, local: LIR.LocalId) Error!bool {
        const local_index = @backingInt(local);
        if (local_index >= self.rc_local.len) dismantleInvariant("ARC dismantle resource table did not cover local");
        if (!self.rc_local[local_index]) return false;
        const fields = ProductFields.of(self.store, self.layouts, local) orelse return false;
        if (self.solution.isBorrowed(local) and !self.is_param[local_index] and self.projected_root[local_index] == .none and self.view_root.items[local_index] == .none) return false;
        // A procedure parameter that a self-tail loop's join also declares is
        // bound by the call on entry and by each loop-back jump, and the
        // field flow follows the loop's back edge like any other path.
        if (self.solution.isJoinParam(local) and !self.explicit_init_join[local_index] and !self.is_param[local_index]) return false;
        if (self.solution.maybeUninitializedCondition(local) != null) return false;

        for (0..fields.len()) |i| {
            const field = fields.at(@intCast(i));
            if (self.layouts.layoutContainsRefcounted(self.layouts.getLayout(field.layout))) return true;
        }
        return false;
    }

    fn entryOf(self: *Analysis, local: LIR.LocalId) Error!?*Candidate {
        const index = @backingInt(local);
        switch (self.state[index]) {
            .ineligible, .transparent_alias, .view => return null,
            .candidate => return self.candidates.getPtr(index).?,
            .unknown => {
                if (!try self.passesGate(local)) {
                    self.state[index] = .ineligible;
                    return null;
                }
                self.state[index] = .candidate;
                const slot = try self.candidates.getOrPut(self.gpa, index);
                slot.value_ptr.* = .{};
                return slot.value_ptr;
            },
        }
    }

    /// The container a source local stands for: itself, or its alias root.
    fn resolveRoot(self: *const Analysis, local: LIR.LocalId) LIR.LocalId {
        const index = @backingInt(local);
        if (self.equivalencedTo(local)) |representative| return representative;
        if (self.state[index] == .transparent_alias or self.state[index] == .view) {
            return @fromBackingInt(self.alias_root.get(index));
        }
        return local;
    }

    /// The dominating representative whose container a complete read of
    /// `local` stands for, when `local` is solved borrowed: it then shares
    /// the representative's unit, and its definition is materialized as the
    /// representative's alias when that representative takes. A local solved
    /// owned holds a unit of its own, which its definition receives as a
    /// whole use of the representative, so it is a container of its own.
    fn equivalencedTo(self: *const Analysis, local: LIR.LocalId) ?LIR.LocalId {
        const index = @backingInt(local);
        const container = self.projected_container[index].get() orelse return null;
        if (container == index or !self.solution.isBorrowed(local)) return null;
        return @fromBackingInt(container);
    }

    /// The local outside every view that a field read of `source` reads
    /// through: `source` itself, or the local its view was read out of. A
    /// repeated complete read is its own container here rather than the
    /// representative it stands for, because only a mention of the repeat
    /// reaches the containers the repeat borrows from.
    fn readContainer(self: *const Analysis, source: LIR.LocalId) LIR.LocalId {
        if (!self.isView(source)) return source;
        return @fromBackingInt(self.view_source.get(self.view_head.get(@backingInt(source))));
    }

    fn isView(self: *const Analysis, local: LIR.LocalId) bool {
        return self.state[@backingInt(local)] == .view;
    }

    fn disqualify(self: *Analysis, local: LIR.LocalId) void {
        const root = self.resolveRoot(local);
        const index = @backingInt(root);
        if (self.state[index] == .candidate) {
            if (self.candidates.getPtr(index)) |candidate| candidate.disqualified = true;
        }
        self.state[index] = .ineligible;
    }

    /// Records an operand mention of a solved-borrowed refcounted local.
    fn noteMention(self: *Analysis, stmt: LIR.CFStmtId, local: LIR.LocalId) Error!void {
        const index = @backingInt(local);
        if (!self.rc_local[index] or !self.solution.isBorrowed(local)) return;
        try self.mention_builder.add(self.gpa, @intCast(index), @backingInt(stmt));
    }

    /// Any occurrence that is not a field read: the local (or the container
    /// it aliases) cannot dismantle.
    fn useWhole(self: *Analysis, stmt: LIR.CFStmtId, local: LIR.LocalId) Error!void {
        try self.noteMention(stmt, local);
        try self.touchUnion(local);
        // A view's other uses are borrow observations of its slots, which
        // its borrow forest replays against the root's takes. The view
        // itself cannot dismantle.
        if (self.isView(local)) {
            self.viewCandidateOf(local).disqualified = true;
            return;
        }
        self.disqualify(local);
    }

    /// The container a view local stands for once its view holds its slots.
    fn viewCandidateOf(self: *Analysis, local: LIR.LocalId) *Candidate {
        return self.view_candidates.getPtr(self.view_head.get(@backingInt(local))) orelse
            dismantleInvariant("ARC dismantle view had no container entry");
    }

    /// A whole-value use of the container as an operand—moved into an
    /// aggregate or a call, returned, or join-carried. The container stays
    /// eligible; the dataflow rejects takes that could run before it.
    fn useWholeAt(self: *Analysis, local: LIR.LocalId, stmt: LIR.CFStmtId) Error!void {
        try self.noteMention(stmt, local);
        try self.useUnionWholeAt(local, stmt);
        if (self.isView(local)) {
            try self.viewCandidateOf(local).whole_uses.append(self.gpa, stmt);
            return;
        }
        const root = self.resolveRoot(local);
        const candidate = (try self.entryOf(root)) orelse return;
        try candidate.whole_uses.append(self.gpa, stmt);
    }

    /// Records a call, low-level, or dynamic operation's result, or an
    /// aggregate over a single refcounted operand, solved borrowed from a container as one value: a
    /// later use of it reads every stored unit of the container, or of the view
    /// once the view holds its slots. A result borrowed from a view or from a
    /// field read's binding is also a member of that read's borrow forest.
    fn noteLentResult(self: *Analysis, target: LIR.LocalId) Error!void {
        if (!self.rc_local[@backingInt(target)] or !self.solution.isBorrowed(target)) return;
        const lender = self.solution.borrowSourceOf(target) orelse return;
        const root = self.solution.unitLocalOf(lender);
        if (self.unionRootOf(root)) |root_index| {
            const entry = try self.unionEntryOf(root_index);
            try entry.lent_results.append(self.gpa, target);
        }
        if (self.isView(root)) {
            try self.viewCandidateOf(root).lent_results.append(self.gpa, target);
            return;
        }
        // A repeated complete read is an alias of its representative once the
        // representative takes, so the representative is the lender.
        const candidate = (try self.entryOf(self.resolveRoot(root))) orelse return;
        try candidate.lent_results.append(self.gpa, target);
    }

    /// The tag-union root a local's ownership unit belongs to, when that root
    /// could dismantle through a payload view: refcounted, owned outright, and
    /// neither a join parameter nor conditionally initialized.
    fn unionRootOf(self: *Analysis, local: LIR.LocalId) ?u32 {
        const unit = self.solution.unitLocalOf(local);
        const unit_index = @backingInt(unit);
        if (unit_index >= self.rc_local.len or !self.rc_local[unit_index]) return null;
        if (self.layouts.getLayout(self.store.getLocal(unit).layout_idx).tag != .tag_union) return null;
        if (self.solution.isBorrowed(unit) or self.solution.isJoinParam(unit)) return null;
        if (self.solution.maybeUninitializedCondition(unit) != null) return null;
        return unit_index;
    }

    fn unionEntryOf(self: *Analysis, root_index: u32) Error!*UnionRoot {
        const slot = try self.union_roots.getOrPut(self.gpa, root_index);
        if (!slot.found_existing) slot.value_ptr.* = .{};
        return slot.value_ptr;
    }

    /// The tag-union view a local belongs to: a borrowed tag union read out
    /// of a container, or a borrowed alias of one. Such a view holds the
    /// union's unit once its definition takes its slot, and can then
    /// dismantle through a payload view exactly as an owned union does.
    fn unionViewOf(self: *const Analysis, local: LIR.LocalId) ?u32 {
        if (!self.isView(local)) return null;
        const head = self.view_head.get(@backingInt(local));
        const head_local: LIR.LocalId = @fromBackingInt(@intCast(head));
        if (self.layouts.getLayout(self.store.getLocal(head_local).layout_idx).tag != .tag_union) return null;
        return head;
    }

    /// The variants a held tag-union view was read as, when nothing else uses
    /// the union whole. `dismantlesHeldUnion` says which of them it dismantles
    /// through.
    fn heldUnionReads(self: *const Analysis, view: u32) []const UnionRoot.VariantRead {
        const entry = self.union_roots.getPtr(view) orelse return &.{};
        if (entry.disqualified or self.state[view] != .view) return &.{};
        return entry.views.items;
    }

    /// Whether some refcounted field read through the payload `read` of a held
    /// tag-union view binds an owned target.
    fn dismantlesHeldUnion(self: *const Analysis, read: UnionRoot.VariantRead) bool {
        if (self.state[read.view] != .candidate) return false;
        const payload = self.candidates.getPtr(read.view) orelse return false;
        if (payload.disqualified or payload.def_count != 1) return false;
        for (payload.reads.items) |field| {
            if (self.rc_local[@backingInt(field.target)] and !self.solution.isBorrowed(field.target)) return true;
        }
        return false;
    }

    /// A whole use of a tag union (or of an alias sharing its unit) ends its
    /// chance to dismantle.
    fn touchUnion(self: *Analysis, local: LIR.LocalId) Error!void {
        const root_index = self.unionRootOf(local) orelse self.unionViewOf(local) orelse return;
        const entry = try self.unionEntryOf(root_index);
        entry.disqualified = true;
    }

    /// An operand-position whole use of a tag union root (or of an alias
    /// sharing its unit) keeps it eligible: the payload view's dataflow
    /// rejects every take that could run before the use. A tag-union view
    /// holds no unit until its container commits its take, so a whole use
    /// of one ends its chance to dismantle.
    fn useUnionWholeAt(self: *Analysis, local: LIR.LocalId, stmt: LIR.CFStmtId) Error!void {
        if (self.unionRootOf(local)) |root_index| {
            const entry = try self.unionEntryOf(root_index);
            try entry.whole_uses.append(self.gpa, stmt);
            return;
        }
        try self.touchUnion(local);
    }

    /// An owned projection of the complete active payload can spend the union's
    /// slot at the read, even if a sibling keeps the containing record live.
    fn noteOwnedPayloadRead(self: *Analysis, stmt: LIR.CFStmtId, target: LIR.LocalId, op: LIR.RefOp) Error!bool {
        if (self.solution.isBorrowed(target)) return false;
        const view = self.unionViewOf(op.source) orelse return false;
        if (!projectionOwnsAllRc(self.store, self.layouts, op.source, target, encodeProjection(op).?)) return false;
        // If the view itself takes the union, the ordinary complete-projection
        // move applies instead, and is a whole use of the union.
        try (try self.unionEntryOf(view)).whole_uses.append(self.gpa, stmt);
        // The local the view was read out of can itself be borrowed from an
        // enclosing container, whose stored unit this read observes through
        // it.
        try self.noteMention(stmt, self.readContainer(op.source));
        const root = self.resolveRoot(op.source);
        const candidate = (try self.entryOf(root)) orelse return false;
        try self.recordSlotRead(candidate, .{
            .stmt = stmt,
            .target = target,
            .slots = .{ .first = self.view_base[view], .count = 1 },
            .through = .some(view),
        }, self.view_parent.get(view));
        return true;
    }

    /// An owned read of the complete payload of a union root receives the
    /// union's one unit, so it is a whole use of the union.
    fn noteWholePayloadRead(self: *Analysis, stmt: LIR.CFStmtId, target: LIR.LocalId, op: LIR.RefOp) Error!bool {
        if (self.solution.isBorrowed(target) or self.unionRootOf(op.source) == null) return false;
        if (!projectionOwnsAllRc(self.store, self.layouts, op.source, target, encodeProjection(op).?)) return false;
        try self.useWholeAt(op.source, stmt);
        return true;
    }

    const PayloadRead = enum { none, first, again };

    /// A borrowed payload view of a union root that owns every refcounted
    /// byte of the union's active variant. The first view of a variant is the
    /// struct candidate the union dismantles that variant through, and any
    /// later one names the same stored units, as an alias of the first.
    fn notePayloadView(self: *Analysis, stmt: LIR.CFStmtId, next: LIR.CFStmtId, target: LIR.LocalId, op: LIR.RefOp) Error!PayloadRead {
        if (!self.solution.isBorrowed(target)) return .none;
        const root_index = self.unionRootOf(op.source) orelse blk: {
            // A payload view of a tag-union view observes the container's
            // slot until that view's take is committed.
            const view = self.unionViewOf(op.source) orelse return .none;
            try self.noteMention(stmt, op.source);
            break :blk view;
        };
        const projection = encodeProjection(op).?;
        if (!projectionOwnsAllRc(self.store, self.layouts, op.source, target, projection)) return .none;
        const entry = try self.unionEntryOf(root_index);
        const target_index = @backingInt(target);
        for (entry.views.items) |*read| {
            if (read.variant_index != op.variant_index) continue;
            const view: LIR.LocalId = @fromBackingInt(read.view);
            const candidate = (try self.entryOf(view)) orelse {
                entry.disqualified = true;
                return .first;
            };
            if (self.state[target_index] != .unknown) {
                entry.disqualified = true;
                return .first;
            }
            try read.rereads.append(self.gpa, target);
            self.state[target_index] = .transparent_alias;
            self.alias_root.set(target_index, read.view);
            try candidate.alias_defs.append(self.gpa, stmt);
            try candidate.reread_starts.append(self.gpa, next);
            return .again;
        }
        try entry.views.append(self.gpa, .{
            .view = target_index,
            .variant_index = op.variant_index,
            .tag_discriminant = op.tag_discriminant,
        });
        self.view_root.items[target_index] = .some(root_index);
        return .first;
    }

    /// A definition of `local` by `stmt`: one value-producing assignment,
    /// or an explicit initialization edge of a join cell.
    fn noteDef(self: *Analysis, local: LIR.LocalId, stmt: LIR.CFStmtId) Error!void {
        const index = @backingInt(local);
        if (self.equivalencedTo(local) != null) return;
        if (self.state[index] == .transparent_alias or self.state[index] == .view) {
            // A second definition of an alias re-points it; the root can no
            // longer attribute its reads.
            self.disqualify(local);
            self.state[index] = .ineligible;
            return;
        }
        if (self.unionRootOf(local)) |root_index| {
            if (root_index == index) {
                const entry = try self.unionEntryOf(root_index);
                entry.def_count += 1;
                entry.def_stmt = .some(stmt);
            }
        }
        const candidate = (try self.entryOf(local)) orelse return;
        if (self.solution.isJoinParam(local)) {
            const definition = self.store.getCFStmtImmediate(stmt);
            if (definition.* != .set_local or definition.set_local.mode != .initialize_join_param) {
                candidate.disqualified = true;
                return;
            }
            try candidate.join_starts.append(self.gpa, definition.set_local.next);
        }
        candidate.def_count += 1;
        if (candidate.def_count > 1 and !self.solution.isJoinParam(local)) {
            candidate.disqualified = true;
        } else {
            candidate.def_stmt = .some(stmt);
        }
    }

    /// The root container's slots a field read of `source` addresses.
    fn readSlots(self: *const Analysis, source: LIR.LocalId, field_idx: u32, target: LIR.LocalId) SlotRange {
        const view_base: u32 = if (self.isView(source)) self.view_base[@backingInt(source)] else 0;
        const fields = ProductFields.of(self.store, self.layouts, source).?;
        const first = fields.slotBase(field_idx);
        return .{
            .first = view_base + first,
            // Explicit products can give scalar fields no ownership slots.
            // Their source-authored range, not the target's standalone
            // layout count, determines which stored units the read observes.
            .count = if (fields.shape != null)
                fields.slotBase(field_idx + 1) - first
            else
                self.layouts.ownershipSlotCount(self.store.getLocal(target).layout_idx),
        };
    }

    /// Records a field read of `source`, and returns whether it defined a
    /// view, whose definition is then already recorded.
    fn noteFieldRead(self: *Analysis, stmt: LIR.CFStmtId, source: LIR.LocalId, field_idx: u32, target: LIR.LocalId) Error!bool {
        const through_view = self.isView(source);
        if (self.solution.isRepresentationField(target)) {
            if (!through_view) return false;
            const root = self.resolveRoot(source);
            const candidate = (try self.entryOf(root)) orelse return false;
            const through: OptionalU32 = .some(self.view_head.get(@backingInt(source)));
            const slots: SlotRange = .{ .first = self.view_base[@backingInt(source)], .count = 0 };
            try self.recordSlotRead(candidate, .{ .stmt = stmt, .target = target, .slots = slots, .through = through }, through);
            return false;
        }
        const target_index = @backingInt(target);
        const through: OptionalU32 = if (through_view) .some(self.view_head.get(@backingInt(source))) else .none;
        const root = self.resolveRoot(source);
        // A refcounted field read through a borrowed source observes the
        // source's stored unit at the read itself when the target retains.
        // A read through a view is a read of the view's root in its own
        // right instead. The local the view was read out of can itself be
        // borrowed from an enclosing container (a complete projection, or a
        // tag union's payload), whose stored unit the read then observes
        // through it.
        if (self.rc_local[target_index]) {
            if (through_view) self.read_through_view[target_index] = true;
            try self.noteMention(stmt, self.readContainer(source));
        } else if (!through_view and self.solution.mergeSourcesOf(source).len != 0) {
            try self.noteMention(stmt, source);
        }
        const representative_index = self.projected_container[target_index].get() orelse target_index;
        if (representative_index != target_index) {
            // The root settles this read against the representative's plan,
            // so no view it went through can hold it as its own read.
            var next_enclosing = through.get();
            while (next_enclosing) |enclosing| : (next_enclosing = self.view_parent.get(enclosing).get()) {
                (self.view_candidates.getPtr(enclosing) orelse dismantleInvariant("ARC dismantle view had no container entry")).disqualified = true;
            }
            try self.noteEquivalencedRead(stmt, root, self.readSlots(source, field_idx, target), target, @fromBackingInt(@intCast(representative_index)));
            return false;
        }
        const candidate = (try self.entryOf(root)) orelse return false;
        const slots = self.readSlots(source, field_idx, target);
        // A struct read is a view of the slots it covers. A tag union read
        // is a view of its one slot: nothing reads through it except an
        // ownership-complete payload view, which carries the union's whole
        // unit, so it is held exactly when that payload reaches a consuming
        // operand, and it dismantles no further. A boxable field is no view:
        // its slots can sit in one recursion box, which only a take of the
        // whole field releases.
        const target_layout_tag = self.layouts.getLayout(self.store.getLocal(target).layout_idx).tag;
        const boxable = ProductFields.of(self.store, self.layouts, source).?.at(field_idx).boxable;
        const view = self.state[target_index] == .unknown and
            !boxable and
            self.rc_local[target_index] and
            self.solution.isBorrowed(target) and
            !self.is_param[target_index] and
            (target_layout_tag == .struct_ or target_layout_tag == .tag_union) and
            self.projected_root[target_index] == .none and
            self.view_root.items[target_index] == .none;
        if (view) {
            self.state[target_index] = .view;
            self.alias_root.set(target_index, @backingInt(root));
            self.view_base[target_index] = slots.first;
            self.view_head.set(target_index, target_index);
            self.view_source.set(target_index, @backingInt(self.readContainer(source)));
            self.view_parent.set(target_index, through);
            try self.view_candidates.put(self.gpa, target_index, .{ .def_stmt = .some(stmt), .def_count = 1 });
        }
        try self.recordSlotRead(candidate, .{
            .stmt = stmt,
            .target = target,
            .slots = slots,
            .view = view,
            .boxable = boxable,
            .through = through,
        }, through);
        return view;
    }

    fn recordSlotRead(self: *Analysis, candidate: *Candidate, read: Read, enclosing_view: OptionalU32) Error!void {
        try candidate.reads.append(self.gpa, read);
        // Every view the read went through reads the same slots, from its
        // own base, as the container it becomes when it holds them.
        var next_enclosing = enclosing_view.get();
        while (next_enclosing) |enclosing| : (next_enclosing = self.view_parent.get(enclosing).get()) {
            const enclosing_candidate = self.view_candidates.getPtr(enclosing) orelse
                dismantleInvariant("ARC dismantle view had no container entry");
            var relative = read;
            relative.slots.first -= self.view_base[enclosing];
            try enclosing_candidate.reads.append(self.gpa, relative);
        }
    }

    /// A complete read canonicalized to a dominating representative. If the
    /// representative commits a plan, the read is materialized as a pure
    /// alias of it and is scanned as that alias now: a target solved owned
    /// is a whole use of the representative, and a borrowed target reads
    /// through it.
    /// The root defers the read until the representative's plan is known;
    /// the representative's plan never depends on the root's, so solving
    /// representatives first settles every deferred read exactly once. The
    /// read's mention stays on the root: the representative's defining read
    /// dominates this one, so the root's flow already observes the field
    /// before it, and a mention of the representative here would poison the
    /// root's own take when the read rejoins its field reads.
    fn noteEquivalencedRead(self: *Analysis, stmt: LIR.CFStmtId, root: LIR.LocalId, slots: SlotRange, target: LIR.LocalId, representative: LIR.LocalId) Error!void {
        const head = &self.projection_alias_heads.items[@backingInt(representative)];
        try self.projection_aliases.append(self.gpa, .{ .stmt = stmt, .target = target, .root = root, .next = head.* });
        head.* = .some(@intCast(self.projection_aliases.items.len - 1));
        if (!self.solution.isBorrowed(target)) {
            if (try self.entryOf(representative)) |candidate| try candidate.whole_uses.append(self.gpa, stmt);
        }
        const root_candidate = (try self.entryOf(root)) orelse return;
        try root_candidate.equivalenced_reads.append(self.gpa, .{
            .read = .{ .stmt = stmt, .target = target, .slots = slots },
            .representative = representative,
        });
    }

    fn noteAliasDef(self: *Analysis, stmt: LIR.CFStmtId, target: LIR.LocalId, source: LIR.LocalId) Error!void {
        const target_index = @backingInt(target);
        if (self.state[target_index] == .transparent_alias or self.state[target_index] == .view) {
            // Redefinition of an existing alias: neither its old nor its new
            // root can attribute reads through it.
            self.disqualify(target);
            self.disqualify(source);
            self.state[target_index] = .ineligible;
            return;
        }
        if (self.isView(source)) {
            const source_index = @backingInt(source);
            if (self.solution.isBorrowed(target) and self.state[target_index] == .unknown) {
                // A borrowed alias of a view is the same view.
                self.state[target_index] = .view;
                self.alias_root.set(target_index, self.alias_root.get(source_index));
                self.view_base[target_index] = self.view_base[source_index];
                self.view_head.set(target_index, self.view_head.get(source_index));
                return;
            }
            // An owned binding retains the view's slots here, observing
            // them, and holds that retained unit as its own.
            try self.noteMention(stmt, source);
            try self.touchUnion(source);
            try self.viewCandidateOf(source).whole_uses.append(self.gpa, stmt);
            if (self.solution.isBorrowed(target)) {
                self.disqualify(target);
            } else {
                try self.noteDef(target, stmt);
            }
            return;
        }
        const root = self.resolveRoot(source);
        // A borrowed pure alias shares its source's unit. Its liveness leader
        // is the container for an owned struct but the union root for a
        // payload view, so the unit chain is the same-value test that covers
        // both.
        const explicit_projected_alias = self.projected_container[target_index].get() == @backingInt(root);
        const transparent = self.solution.isBorrowed(target) and
            (explicit_projected_alias or self.solution.isRepresentationAlias(target) or self.solution.leaderOf(target) == root or self.solution.unitLocalOf(target) == root) and
            ((try self.entryOf(root)) != null);
        if (transparent) {
            // The alias target itself can never be a container.
            if (self.state[target_index] == .candidate) {
                if (self.candidates.getPtr(target_index)) |candidate| candidate.disqualified = true;
            }
            self.state[target_index] = .transparent_alias;
            self.alias_root.set(target_index, @backingInt(root));
            try (try self.entryOf(root)).?.alias_defs.append(self.gpa, stmt);
        } else if (self.solution.isRepresentationAlias(target)) {
            self.disqualify(target);
        } else {
            // An owned same-value binding is a path-local whole use. It can
            // move an intact container on this edge, while takes on mutually
            // exclusive edges keep their exact residual states. A borrowed
            // alias sharing a tag union's unit carries its variant knowledge
            // and is no use of the union.
            const union_alias = self.solution.isBorrowed(target) and
                self.unionRootOf(source) != null and
                self.unionRootOf(source) == self.unionRootOf(target);
            if (!union_alias) try self.useUnionWholeAt(source, stmt);
            // Binding the alias reads the source's stored units here.
            try self.noteMention(stmt, source);
            if (try self.entryOf(root)) |candidate| try candidate.whole_uses.append(self.gpa, stmt);
            if (self.solution.isBorrowed(target)) {
                self.disqualify(target);
            } else {
                // The owned binding holds its own unit, received by this
                // statement whether it moved the source's unit or retained
                // a new one, so it is a container defined here.
                try self.noteDef(target, stmt);
            }
        }
    }
};

/// Candidate-local backward may-observation solution. Each procedure's
/// statement graph is reversed once, as the field walk follows it; every
/// candidate then walks back only from its own reads, and each field bit
/// crosses each edge at most once. Edge masks end precisely the old field
/// lifetimes restored on that edge.
const FutureFields = struct {
    const Node = struct {
        stmt: LIR.CFStmtId,
        observed: u64 = 0,
        pending: u64 = 0,
    };

    /// One edge of the field walk, stored at its target.
    const Predecessor = struct {
        target: LIR.CFStmtId,
        source: LIR.CFStmtId,
        /// The switch branch index for `.branch`, the rebound local for `.rebind`.
        label: u32,
        kind: Kind,

        const Kind = enum(u8) {
            plain,
            branch,
            default_branch,
            /// A `set_local` edge, which a candidate rebinding that local ends.
            rebind,
        };
    };

    /// One procedure's reversed field-walk graph, as spans of the shared pools.
    const ProcGraph = struct {
        predecessors_start: u32,
        predecessors_len: u32,
    };

    indices: collections.DenseMap(LIR.CFStmtId, u32),
    nodes: std.ArrayList(Node) = .empty,
    work: std.ArrayList(u32) = .empty,
    /// Every built procedure's edges, grouped by procedure and sorted by
    /// target within each group.
    predecessors: std.ArrayList(Predecessor) = .empty,
    seen: collections.DenseMap(LIR.CFStmtId, void),
    stack: std.ArrayList(LIR.CFStmtId) = .empty,

    fn init(gpa: Allocator) FutureFields {
        return .{
            .indices = collections.DenseMap(LIR.CFStmtId, u32).init(gpa),
            .seen = collections.DenseMap(LIR.CFStmtId, void).init(gpa),
        };
    }

    fn deinit(self: *FutureFields, gpa: Allocator) void {
        self.indices.deinit();
        self.nodes.deinit(gpa);
        self.work.deinit(gpa);
        self.predecessors.deinit(gpa);
        self.seen.deinit();
        self.stack.deinit(gpa);
    }

    fn addPredecessor(self: *FutureFields, gpa: Allocator, source: LIR.CFStmtId, target: LIR.CFStmtId, kind: Predecessor.Kind, label: u32) Error!void {
        try self.predecessors.append(gpa, .{ .target = target, .source = source, .label = label, .kind = kind });
    }

    fn predecessorTargetLessThan(_: void, a: Predecessor, b: Predecessor) bool {
        return @backingInt(a.target) < @backingInt(b.target);
    }

    /// Reverse the field walk over every statement reachable from `roots`.
    /// Join bodies are entered through the jumps that name them, and a switch
    /// continuation is not an edge of the walk; both are still visited so
    /// that every statement a read can reach has its incoming edges.
    fn buildProcGraph(
        self: *FutureFields,
        gpa: Allocator,
        store: *const LirStore,
        roots: []const LIR.CFStmtId,
        joins: *const collections.DenseMap(u32, LIR.CFStmtId),
    ) Error!ProcGraph {
        const predecessors_start = self.predecessors.items.len;
        self.seen.clearRetainingCapacity();
        self.stack.clearRetainingCapacity();
        try self.stack.appendSlice(gpa, roots);
        while (self.stack.pop()) |cursor| {
            if ((try self.seen.getOrPut(cursor)).found_existing) continue;
            const reached = self.stack.items.len;
            try body_clone.appendSuccessors(store, &self.stack, cursor, gpa);
            switch (store.getCFStmtImmediate(cursor).*) {
                .set_local => |stmt| try self.addPredecessor(gpa, cursor, stmt.next, .rebind, @backingInt(stmt.target)),
                .join => |stmt| try self.addPredecessor(gpa, cursor, stmt.remainder, .plain, 0),
                .jump => |stmt| {
                    if (joins.get(@backingInt(stmt.target))) |body| try self.addPredecessor(gpa, cursor, body, .plain, 0);
                },
                .switch_stmt => |stmt| {
                    const branches = store.getCFSwitchBranches(stmt.branches);
                    for (0..GuardedList.borrowLen(branches)) |branch_index| {
                        try self.addPredecessor(gpa, cursor, GuardedList.at(branches, branch_index).body, .branch, @intCast(branch_index));
                    }
                    try self.addPredecessor(gpa, cursor, stmt.default_branch, .default_branch, 0);
                },
                .init_uninitialized,
                .assign_ref,
                .assign_literal,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_low_level,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .ret,
                .crash,
                .dyn,
                => for (self.stack.items[reached..]) |next| try self.addPredecessor(gpa, cursor, next, .plain, 0),
            }
        }
        const group = self.predecessors.items[predecessors_start..];
        std.sort.pdq(Predecessor, group, {}, predecessorTargetLessThan);
        return .{
            .predecessors_start = @intCast(predecessors_start),
            .predecessors_len = @intCast(group.len),
        };
    }

    fn predecessorsOf(self: *const FutureFields, graph: ProcGraph, stmt: LIR.CFStmtId) []const Predecessor {
        const group = self.predecessors.items[graph.predecessors_start..][0..graph.predecessors_len];
        const target = @backingInt(stmt);
        var low: usize = 0;
        var high: usize = group.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            if (@backingInt(group[mid].target) < target) low = mid + 1 else high = mid;
        }
        var end = low;
        while (end < group.len and group[end].target == stmt) end += 1;
        return group[low..end];
    }

    fn clear(self: *FutureFields) void {
        self.indices.clearRetainingCapacity();
        self.nodes.clearRetainingCapacity();
        self.work.clearRetainingCapacity();
    }

    fn node(self: *FutureFields, gpa: Allocator, stmt: LIR.CFStmtId) Error!u32 {
        if (self.indices.get(stmt)) |index| return index;
        const index: u32 = @intCast(self.nodes.items.len);
        try self.nodes.ensureUnusedCapacity(gpa, 1);
        try self.indices.put(stmt, index);
        self.nodes.appendAssumeCapacity(.{ .stmt = stmt });
        return index;
    }

    fn observe(self: *FutureFields, gpa: Allocator, stmt: LIR.CFStmtId, bits: u64) Error!void {
        if (bits == 0) return;
        const index = try self.node(gpa, stmt);
        const target = &self.nodes.items[index];
        const added = bits & ~target.observed;
        if (added == 0) return;
        if (target.pending == 0) try self.work.append(gpa, index);
        target.observed |= added;
        target.pending |= added;
    }

    fn observed(self: *const FutureFields, stmt: LIR.CFStmtId) u64 {
        const index = self.indices.get(stmt) orelse return 0;
        return self.nodes.items[index].observed;
    }

    fn compute(
        self: *FutureFields,
        gpa: Allocator,
        store: *const LirStore,
        solution: *const arc_solve.Solution,
        local: LIR.LocalId,
        graph: ProcGraph,
        reads: *const collections.DenseMap(LIR.CFStmtId, ReadKind),
        receipts: []const FieldRestitution,
        redefinition: ?LIR.CFStmtId,
    ) Error!void {
        self.clear();
        // Past the container's own single definition, reached through a loop
        // back edge, every read observes the next iteration's value, so that
        // definition observes nothing and no observation crosses it.
        var read_it = reads.constIterator();
        while (read_it.next()) |read| {
            if (redefinition) |def_stmt| if (read.key_ptr.* == def_stmt) continue;
            try self.observe(gpa, read.key_ptr.*, read.value_ptr.bit);
        }
        while (self.work.pop()) |index| {
            const bits = self.nodes.items[index].pending;
            self.nodes.items[index].pending = 0;
            for (self.predecessorsOf(graph, self.nodes.items[index].stmt)) |edge| {
                if (redefinition) |def_stmt| if (edge.source == def_stmt) continue;
                const preserved: u64 = switch (edge.kind) {
                    .plain => ~@as(u64, 0),
                    .rebind => if (edge.label == @backingInt(local)) 0 else ~@as(u64, 0),
                    .branch => if (receipts.len == 0) ~@as(u64, 0) else blk: {
                        const branches = store.getCFSwitchBranches(store.getCFStmtImmediate(edge.source).switch_stmt.branches);
                        break :blk ~restoredFieldMaskForBranch(solution, receipts, edge.source, GuardedList.at(branches, edge.label).value);
                    },
                    .default_branch => if (receipts.len == 0) ~@as(u64, 0) else ~restoredFieldMaskForDefault(solution, store, receipts, edge.source),
                };
                try self.observe(gpa, edge.source, bits & preserved);
            }
        }
    }
};

/// Independent test oracle: the original per-read traversal.
/// Proves whether a stored field is observed again in this definition. Every
/// reachable statement is visited once; explicit reinitialization and outcome
/// restitution end the old field lifetime on their respective edges.
fn fieldObservedAfter(
    gpa: Allocator,
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    local: LIR.LocalId,
    bit: u64,
    start: LIR.CFStmtId,
    reads: *const collections.DenseMap(LIR.CFStmtId, ReadKind),
    joins: *const collections.DenseMap(u32, LIR.CFStmtId),
    receipts: []const FieldRestitution,
    redefinition: ?LIR.CFStmtId,
    visits: *usize,
) Error!bool {
    var seen = collections.DenseMap(LIR.CFStmtId, void).init(gpa);
    defer seen.deinit();
    var work = std.ArrayList(LIR.CFStmtId).empty;
    defer work.deinit(gpa);
    try work.append(gpa, start);
    while (work.pop()) |cursor| {
        if ((try seen.getOrPut(cursor)).found_existing) continue;
        visits.* += 1;
        // Past the container's own single definition, reached through a
        // loop back edge, every read observes the next iteration's value.
        if (redefinition) |def_stmt| if (cursor == def_stmt) continue;
        if (reads.get(cursor)) |read| {
            if (read.bit & bit != 0) return true;
        }
        switch (store.getCFStmtImmediate(cursor).*) {
            .set_local => |stmt| {
                if (stmt.target != local) try work.append(gpa, stmt.next);
            },
            .join => |stmt| try work.append(gpa, stmt.remainder),
            .jump => |stmt| {
                if (joins.get(@backingInt(stmt.target))) |body| try work.append(gpa, body);
            },
            .switch_stmt => |stmt| {
                const branches = store.getCFSwitchBranches(stmt.branches);
                for (0..GuardedList.borrowLen(branches)) |index| {
                    const branch = GuardedList.at(branches, index);
                    if (restoredFieldMaskForBranch(solution, receipts, cursor, branch.value) & bit == 0) {
                        try work.append(gpa, branch.body);
                    }
                }
                if (restoredFieldMaskForDefault(solution, store, receipts, cursor) & bit == 0) {
                    try work.append(gpa, stmt.default_branch);
                }
            },
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .ret,
            .crash,
            .dyn,
            => try body_clone.appendSuccessors(store, &work, cursor, gpa),
        }
    }
    return false;
}

/// Join bodies indexed by join-parameter local for one procedure, built once
/// alongside `proc_joins` so `collectFieldDeaths` looks up a join parameter's
/// bodies in O(joins for local) without scanning the procedure's statements.
const JoinParamBodies = struct {
    const Node = struct {
        body: LIR.CFStmtId,
        next: OptionalU32,
    };

    heads: collections.DenseMap(LIR.LocalId, u32),
    nodes: std.ArrayList(Node) = .empty,

    fn init(gpa: Allocator) JoinParamBodies {
        return .{
            .heads = .init(gpa),
            .nodes = .empty,
        };
    }

    fn deinit(self: *JoinParamBodies, gpa: Allocator) void {
        self.heads.deinit();
        self.nodes.deinit(gpa);
    }

    fn record(self: *JoinParamBodies, gpa: Allocator, param: LIR.LocalId, body: LIR.CFStmtId) Error!void {
        const slot = try self.heads.getOrPut(param);
        if (slot.found_existing and self.nodes.items[slot.value_ptr.*].body == body) return;
        const node_index: u32 = @intCast(self.nodes.items.len);
        const prev: OptionalU32 = if (slot.found_existing) .some(slot.value_ptr.*) else .none;
        try self.nodes.append(gpa, .{ .body = body, .next = prev });
        slot.value_ptr.* = node_index;
    }

    fn firstNode(self: *const JoinParamBodies, param: LIR.LocalId) OptionalU32 {
        return if (self.heads.get(param)) |head| .some(head) else .none;
    }
};

/// Index one procedure's structural CFG. Jump targets use procedure-local
/// identities, so a field-use walk must never resolve them through another
/// procedure's join declaration. `stmts` is every statement reachable from the
/// procedure's body.
fn collectProcJoinBodies(
    gpa: Allocator,
    store: *const LirStore,
    stmts: []const LIR.CFStmtId,
    joins: *collections.DenseMap(u32, LIR.CFStmtId),
    param_bodies: ?*JoinParamBodies,
) Error!void {
    for (stmts) |stmt_id| {
        const stmt = store.getCFStmtImmediate(stmt_id);
        if (stmt.* != .join) continue;
        const entry = try joins.getOrPut(@backingInt(stmt.join.id));
        if (entry.found_existing) {
            if (entry.value_ptr.* != stmt.join.body) dismantleInvariant("procedure contains two bodies for one join identity");
        } else {
            entry.value_ptr.* = stmt.join.body;
        }
        if (param_bodies) |map| {
            const params = store.getLocalSpan(stmt.join.params);
            for (0..GuardedList.borrowLen(params)) |position| {
                try map.record(gpa, GuardedList.at(params, position), stmt.join.body);
            }
        }
    }
}

test "future field uses resolve joins in their procedure" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    const container = try store.addLocal(.{ .layout_idx = .str });
    const field = try store.addLocal(.{ .layout_idx = .str });
    var join_ids = body_clone.JoinParamIndex.init(gpa);
    defer join_ids.deinit();
    const join_id = join_ids.freshJoinPoint();
    const exit = try store.addCFStmt(.{ .ret = .{ .value = field } }, .test_fixture);
    const back_edge = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const read = try store.addCFStmt(.{ .assign_ref = .{
        .target = field,
        .op = .field(container, 0),
        .next = back_edge,
    } }, .test_fixture);
    const loop_proc = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = .empty(),
        .body = read,
        .remainder = back_edge,
    } }, .test_fixture);
    const other_proc = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = .empty(),
        .body = exit,
        .remainder = back_edge,
    } }, .test_fixture);
    var loop_joins = collections.DenseMap(u32, LIR.CFStmtId).init(gpa);
    defer loop_joins.deinit();
    var other_joins = collections.DenseMap(u32, LIR.CFStmtId).init(gpa);
    defer other_joins.deinit();
    var proc_stmts = std.ArrayList(LIR.CFStmtId).empty;
    defer proc_stmts.deinit(gpa);
    try arc_solve.collectProcStatements(gpa, &store, loop_proc, &proc_stmts);
    try collectProcJoinBodies(gpa, &store, proc_stmts.items, &loop_joins, null);
    try arc_solve.collectProcStatements(gpa, &store, other_proc, &proc_stmts);
    try collectProcJoinBodies(gpa, &store, proc_stmts.items, &other_joins, null);
    try std.testing.expectEqual(read, loop_joins.get(0).?);
    try std.testing.expectEqual(exit, other_joins.get(0).?);

    var reads = collections.DenseMap(LIR.CFStmtId, ReadKind).init(gpa);
    defer reads.deinit();
    try reads.put(read, .{ .bit = 1, .consuming = true });
    const solution: arc_solve.Solution = undefined;
    var future = FutureFields.init(gpa);
    defer future.deinit(gpa);
    const loop_graph = try future.buildProcGraph(gpa, &store, &.{loop_proc}, &loop_joins);
    const other_graph = try future.buildProcGraph(gpa, &store, &.{other_proc}, &other_joins);
    try future.compute(gpa, &store, &solution, container, loop_graph, &reads, &.{}, null);
    try std.testing.expect(future.observed(back_edge) & 1 != 0);
    try future.compute(gpa, &store, &solution, container, other_graph, &reads, &.{}, null);
    try std.testing.expect(future.observed(back_edge) & 1 == 0);
}

test "future field observations agree with per-read traversal across joins rebinds and outcomes" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    const local = try store.addLocal(.{ .layout_idx = .str });
    const other = try store.addLocal(.{ .layout_idx = .str });
    const exit = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
    const boundary = try store.addCFStmt(.runtime_error, .test_fixture);
    // Reserve the two procedure-local join identities before building their
    // bodies, which contain forward references to the enclosing joins.
    var join_ids: [2]LIR.JoinPointId = undefined;
    for (&join_ids, 0..) |*id, index| id.* = @fromBackingInt(@intCast(index));
    const outer_id = join_ids[0];
    const nested_id = join_ids[1];
    const jump = try store.addCFStmt(.{ .jump = .{ .target = outer_id } }, .test_fixture);
    const rebind = try store.addCFStmt(.{ .set_local = .{
        .target = local,
        .value = other,
        .mode = .initialize_join_param,
        .next = jump,
    } }, .test_fixture);
    const read = try store.addCFStmt(.{ .assign_ref = .{
        .target = other,
        .op = .field(local, 0),
        .next = rebind,
    } }, .test_fixture);
    const branch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = other,
        .branches = try store.addCFSwitchBranches(&.{
            .{ .value = 0, .body = read },
            .{ .value = 1, .body = boundary },
        }),
        .default_branch = read,
    } }, .test_fixture);
    const nested_jump = try store.addCFStmt(.{ .jump = .{ .target = nested_id } }, .test_fixture);
    const nested = try store.addCFStmt(.{ .join = .{
        .id = nested_id,
        .params = .empty(),
        .body = branch,
        .remainder = nested_jump,
    } }, .test_fixture);
    const outer = try store.addCFStmt(.{ .join = .{
        .id = outer_id,
        .params = .empty(),
        .body = nested,
        .remainder = jump,
    } }, .test_fixture);
    var joins = collections.DenseMap(u32, LIR.CFStmtId).init(gpa);
    defer joins.deinit();
    try joins.put(@backingInt(outer_id), nested);
    try joins.put(@backingInt(nested_id), branch);
    var reads = collections.DenseMap(LIR.CFStmtId, ReadKind).init(gpa);
    defer reads.deinit();
    try reads.put(read, .{ .bit = 1, .consuming = false });
    // Models the already-expanded borrowed descendant/whole-value mentions.
    try reads.put(rebind, .{ .bit = 2, .consuming = false });
    const starts = [_]LIR.CFStmtId{ exit, boundary, jump, rebind, read, branch, nested_jump, nested, outer };
    var probes: [starts.len]LIR.CFStmtId = undefined;
    for (starts, &probes) |start, *probe| {
        probe.* = try store.addCFStmt(.{ .assign_ref = .{
            .target = other,
            .op = .field(local, 2),
            .next = start,
        } }, .test_fixture);
        try reads.put(probe.*, .{ .bit = 4, .consuming = true });
    }
    // These queries consume only join membership and the outcome signature
    // table; keep unrelated solver state undefined so accidental access fails.
    var solution: arc_solve.Solution = undefined;
    solution.sigs = &.{};
    var leaders = [_]u32{ 0, 1 };
    solution.leader = &leaders;
    solution.join_param = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(gpa, 2);
    defer solution.join_param.deinit(gpa);
    var outcomes = [_]arc_sig.Outcome{
        .{ .discriminant = 0, .restituted_params = 0 },
        .{ .discriminant = 1, .restituted_params = 0 },
        .{ .discriminant = 2, .restituted_params = 0 },
        .{ .discriminant = 3, .restituted_params = 0 },
    };
    solution.outcomes = &outcomes;
    const receipts = [_]FieldRestitution{.{
        .call_arg = .{ .stmt = read, .position = 0 },
        .projection = read,
        .switch_stmt = branch,
        .field_mask = 1,
        .outcomes = .{ .start = 0, .len = 4 },
    }};
    var future = FutureFields.init(gpa);
    defer future.deinit(gpa);
    for (0..128) |configuration| {
        for (&outcomes, 0..) |*outcome, index| outcome.restituted_params = @intCast((configuration >> @intCast(index)) & 1);
        if (configuration & 16 != 0) solution.join_param.set(0) else solution.join_param.unset(0);
        store.getCFStmtPtr(rebind).set_local.target = if (configuration & 32 != 0) local else other;
        try joins.put(0, if (configuration & 64 != 0) nested else exit);
        const graph = try future.buildProcGraph(gpa, &store, &probes, &joins);
        try future.compute(gpa, &store, &solution, local, graph, &reads, &receipts, null);
        for (starts) |start| {
            for ([_]u64{ 1, 2, 4 }) |bit| {
                var visits: usize = 0;
                const expected = try fieldObservedAfter(gpa, &store, &solution, local, bit, start, &reads, &joins, &receipts, null, &visits);
                try std.testing.expectEqual(expected, future.observed(start) & bit != 0);
            }
        }
    }
}

test "future field observations share one reversed CFG across many consuming reads" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    const local = try store.addLocal(.{ .layout_idx = .str });
    var start = try store.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    const exit = start;
    // Mutually exclusive consuming reads share a long continuation observing
    // another field: the old DFS cannot exit early for any of their queries.
    for (0..255) |_| {
        start = try store.addCFStmt(.{ .assign_ref = .{
            .target = local,
            .op = .local(local),
            .next = start,
        } }, .test_fixture);
    }
    var reads = collections.DenseMap(LIR.CFStmtId, ReadKind).init(gpa);
    defer reads.deinit();
    try reads.put(exit, .{ .bit = 2, .consuming = false });
    var probes = std.ArrayList(LIR.CFStmtId).empty;
    defer probes.deinit(gpa);
    var joins = collections.DenseMap(u32, LIR.CFStmtId).init(gpa);
    var solution: arc_solve.Solution = undefined;
    solution.leader = &.{};
    solution.join_param = .{};
    solution.sigs = &.{};
    solution.outcomes = &.{};
    var future = FutureFields.init(gpa);
    defer future.deinit(gpa);
    for ([_]usize{ 1, 16, 256 }) |count| {
        while (reads.count() <= count) {
            const probe = try store.addCFStmt(.{ .assign_ref = .{
                .target = local,
                .op = .field(local, 0),
                .next = start,
            } }, .test_fixture);
            try reads.put(probe, .{ .bit = 1, .consuming = true });
            try probes.append(gpa, probe);
        }
        var old_visits: usize = 0;
        for (0..count) |_| {
            try std.testing.expect(!try fieldObservedAfter(gpa, &store, &solution, local, 1, start, &reads, &joins, &.{}, null, &old_visits));
        }
        const graph = try future.buildProcGraph(gpa, &store, probes.items, &joins);
        try future.compute(gpa, &store, &solution, local, graph, &reads, &.{}, null);
        try std.testing.expectEqual(@as(usize, 256) * count, old_visits);
        // The shared continuation and each read are solved once.
        try std.testing.expectEqual(@as(usize, 256) + count, future.nodes.items.len);
        try std.testing.expectEqual(@as(usize, 255) + count, graph.predecessors_len);
        try std.testing.expectEqual(@as(u64, 2), future.observed(start));
    }
}

/// Per-field take dataflow state at one point in a candidate's region. The
/// may/must pair rejects double takes and post-take observations. Divergent
/// exits are allowed: ARC carries their exact residual masks and normalizes
/// them explicitly at the merge.
const FlowState = struct {
    may: u64,
    must: u64,

    fn meet(a: FlowState, b: FlowState) FlowState {
        return .{ .may = a.may | b.may, .must = a.must & b.must };
    }

    fn eql(a: FlowState, b: FlowState) bool {
        return a.may == b.may and a.must == b.must;
    }
};

/// How one statement reads the candidate under dataflow: which field's bit
/// it touches and whether it consumes (owned result) or borrows.
const ReadKind = struct {
    bit: u64,
    consuming: bool,
    visited: bool = false,
    /// A consuming operand of a borrowed read's binding rather than a read.
    site: bool = false,
    /// A whole use of the tag union a payload view dismantles, or a use of a
    /// value the union lends as a whole, and nothing else. The flow follows
    /// every path from the view's definition, so a use it never reaches runs
    /// after no take and observes nothing taken.
    union_whole_use: bool = false,
    /// The fields the statement reads through mentions of borrows of the
    /// candidate's stored units: field-read forests and lent results. At a
    /// whole-move site these are the fields its other operands read.
    borrowed: u64 = 0,
    /// The fields in `borrowed` that more than one such mention reads. Where a
    /// struct read out of the candidate moves, its operand is one of them, so
    /// these are the fields of it another operand reads.
    shared: u64 = 0,
    /// The statement uses the candidate, or the union it views, whole.
    whole_use: bool = false,

    fn borrow(self: *ReadKind, bit: u64) void {
        self.shared |= self.borrowed & bit;
        self.borrowed |= bit;
    }
};

/// Records that `stmt` observes the fields in `bit` without consuming them.
/// A statement already recorded as a consuming read of its own cannot also
/// observe them, so those fields are poisoned instead; any other recorded
/// occurrence becomes an observation of them as well.
fn observeFields(
    read_kinds: *collections.DenseMap(LIR.CFStmtId, ReadKind),
    forced_poison: *u64,
    stmt: LIR.CFStmtId,
    bit: u64,
) Error!void {
    const slot = try read_kinds.getOrPut(stmt);
    if (!slot.found_existing) {
        slot.value_ptr.* = .{ .bit = bit, .consuming = false, .borrowed = bit };
        return;
    }
    slot.value_ptr.borrow(bit);
    slot.value_ptr.union_whole_use = false;
    if (slot.value_ptr.consuming and !slot.value_ptr.site) {
        forced_poison.* |= bit;
    } else {
        slot.value_ptr.consuming = false;
        slot.value_ptr.site = false;
        slot.value_ptr.bit |= bit;
    }
}

/// The later complete reads folded into a member of a borrowed read's
/// forest. Once the member holds a committed take, each is materialized as
/// the member's alias and reads the stored unit the borrowed read names,
/// although the read itself may belong to another container or to none.
/// An owned alias retains that unit at its definition, which observes the
/// fields in `bit` there. A borrowed alias holds no unit: every mention of
/// its own borrow forest observes them, so it is queued in
/// `alias_observers`, once each. The borrowed aliases this container's own
/// forest walk roots forests at (`own_aliases_of`, this container's) are
/// left to that walk.
fn observeProjectionAliases(
    gpa: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    analysis: *const Analysis,
    result: *const Dismantles,
    path_takes: *const PathTakes,
    forest: []const u32,
    forest_mark: []const bool,
    own_aliases_of: ?struct { representative: u32, container: LIR.LocalId },
    bit: u64,
    read_kinds: *collections.DenseMap(LIR.CFStmtId, ReadKind),
    forced_poison: *u64,
    alias_observers: *std.ArrayList(u32),
    queued_observers: *std.AutoHashMapUnmanaged(u32, void),
) Error!void {
    for (forest) |member| {
        var next_alias = analysis.projection_alias_heads.items[member];
        if (next_alias == .none) continue;
        if (!representativeHoldsTake(store, layouts, analysis, result, path_takes, @fromBackingInt(member))) continue;
        while (next_alias.get()) |alias_index| {
            const alias = analysis.projection_aliases.items[alias_index];
            next_alias = alias.next;
            if (!analysis.solution.isBorrowed(alias.target)) {
                try observeFields(read_kinds, forced_poison, alias.stmt, bit);
                continue;
            }
            const target_index = @backingInt(alias.target);
            if (forest_mark[target_index]) continue;
            if (own_aliases_of) |own| {
                if (own.representative == member and own.container == alias.root) continue;
            }
            const queued = try queued_observers.getOrPut(gpa, target_index);
            if (queued.found_existing) continue;
            try alias_observers.append(gpa, target_index);
        }
    }
}

/// A point past which some of a container's refcounted fields are observed
/// on no path while the container is still read afterwards.
const FieldDeathSite = struct {
    point: FieldDeathPoint,
    /// The container's fields nothing observes from the point on.
    mask: u64,
};

/// Whether a statement is a control split, whose successors each begin a
/// branch that releases on entry what it never reads.
fn isControlSplit(store: *const LirStore, stmt: LIR.CFStmtId) bool {
    return switch (store.getCFStmtImmediate(stmt).*) {
        .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set => true,
        .init_uninitialized,
        .assign_ref,
        .assign_literal,
        .assign_call,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .assign_low_level,
        .assign_list,
        .assign_struct,
        .assign_tag,
        .store_struct,
        .store_tag,
        .set_local,
        .debug,
        .expect,
        .expect_err,
        .dyn,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .join,
        .jump,
        .ret,
        .crash,
        => false,
    };
}

/// When `local` carries dynamic descriptor or frame metadata that a straight-line
/// Boxy entry prologue initializes after `start` (before `local` is first read
/// through its own descriptor), returns the last prologue statement defining that
/// metadata or allocating the dynamic frame (`frame_alloc`). Field-death
/// releases must run after that tail rather than at the uninitialized prologue
/// entry. A `.param` dynamic local may address word 0 via an explicit
/// descriptor operand (`field_addr.desc != info.dyn.?.desc`) during this
/// prologue to read its type table before composing its full descriptor.
fn dynamicPrologueTail(store: *const LirStore, start: LIR.CFStmtId, local: LIR.LocalId) ?LIR.CFStmtId {
    const info = store.getLocal(local);
    if (info.dyn == null and info.product == .none) return null;
    const ReadCheck = struct {
        target: LIR.LocalId,
        found: bool = false,
        fn note(self: *@This(), used: LIR.LocalId) void {
            if (used == self.target) self.found = true;
        }
    };
    var tail: ?LIR.CFStmtId = null;
    var cursor = start;
    while (true) {
        const stmt = store.getCFStmtImmediate(cursor).*;
        const next = body_clone.linearNextOrNull(stmt) orelse break;
        const is_param_explicit_field_addr = if (stmt == .dyn and
            info.dyn != null and
            info.dyn.?.storage == .param)
        blk: {
            const dyn_op = store.stmtRow(stmt.dyn.data);
            break :blk dyn_op == .field_addr and
                dyn_op.field_addr.base == local and
                dyn_op.field_addr.desc != info.dyn.?.desc;
        } else false;
        if (!is_param_explicit_field_addr) {
            var reads: ReadCheck = .{ .target = local };
            body_clone.forEachStmtRead(store, stmt, &reads, ReadCheck.note);
            if (reads.found) break;
        }
        const is_frame_alloc = stmt == .dyn and store.stmtRow(stmt.dyn.data) == .frame_alloc;
        const defines_meta = blk: {
            const def = body_clone.definedTarget(stmt) orelse break :blk false;
            if (info.dyn) |dyn_info| {
                if (dyn_info.desc == def) break :blk true;
            }
            if (info.product != .none) {
                const shape = store.stmtRow(info.product);
                const descs = store.getLocalSpan(shape.descriptors);
                for (0..descs.len) |i| {
                    if (GuardedList.at(descs, i) == def) break :blk true;
                }
                const positions = store.getLocalSpan(shape.positions);
                for (0..positions.len) |i| {
                    if (GuardedList.at(positions, i) == def) break :blk true;
                }
            }
            break :blk false;
        };
        if (is_frame_alloc or defines_meta) tail = cursor;
        cursor = next;
    }
    return tail;
}

/// Appends the statements that bind an owned value read out of the container
/// `local`, which raises its own unit of what it reads: the `reads` whose
/// targets own, and each call that lends its owned result out of `local` or
/// out of the target of one of them.
fn collectKeepingReads(
    gpa: Allocator,
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    analysis: *const Analysis,
    rc_local: []const bool,
    local: LIR.LocalId,
    reads: []const Read,
    keeping: *std.ArrayList(LIR.CFStmtId),
) Error!void {
    try appendLendingCalls(gpa, store, solution, analysis, rc_local, local, keeping);
    for (reads) |read| {
        if (!rc_local[@backingInt(read.target)]) continue;
        if (solution.isBorrowed(read.target)) {
            try appendLendingCalls(gpa, store, solution, analysis, rc_local, read.target, keeping);
        } else {
            try keeping.append(gpa, read.stmt);
        }
    }
}

/// Appends the calls whose owned results `lender` lends.
fn appendLendingCalls(
    gpa: Allocator,
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    analysis: *const Analysis,
    rc_local: []const bool,
    lender: LIR.LocalId,
    keeping: *std.ArrayList(LIR.CFStmtId),
) Error!void {
    for (analysis.mentions.group(@backingInt(lender))) |mention| {
        const stmt_id: LIR.CFStmtId = @fromBackingInt(mention);
        const stmt = store.getCFStmtImmediate(stmt_id);
        if (stmt.* != .assign_call) continue;
        const call = stmt.assign_call;
        const sig = solution.sigOf(call.proc);
        if (sig.ret_mode != .borrowed or !rc_local[@backingInt(call.target)] or solution.isBorrowed(call.target)) continue;
        const args = store.getLocalSpan(call.args);
        for (0..@min(GuardedList.borrowLen(args), arc_sig.tracked_param_count)) |position| {
            if (GuardedList.at(args, position) != lender or (sig.ret_lenders & arc_sig.paramBit(position).?) == 0) continue;
            try keeping.append(gpa, stmt_id);
            break;
        }
    }
}

/// The points where fields of the container `local` die before the container
/// does, from its solved future field observations. A field that no path
/// observes past a point holds a stored unit nothing will read again, so it
/// is released there, the field-level form of the earliest-placement rule,
/// instead of waiting for the container's last read, which may read only
/// other fields or the container's scalar bytes. The points are right after
/// the container's definition, right after a straight-line statement that
/// observes one of the dying fields, and where a successor of a control
/// split that observes one of them begins. A container with no defining
/// statement of its own receives its value where a body begins: an owned
/// parameter at its procedure's body (`param_body`), a join parameter at the
/// body of each join in `join_param_bodies` that lists it among its
/// parameters. Its fields nothing
/// observes from there on die there. A point after which nothing observes
/// the container at all is its ordinary death and needs no site, unless a
/// view that holds some of its slots can still be read there, which keeps the
/// container.
fn collectFieldDeaths(
    gpa: Allocator,
    store: *const LirStore,
    future_fields: *const FutureFields,
    graph: FutureFields.ProcGraph,
    local: LIR.LocalId,
    reads: *const collections.DenseMap(LIR.CFStmtId, ReadKind),
    definition: ?LIR.CFStmtId,
    param_prologue_start: ?LIR.CFStmtId,
    param_body: ?LIR.CFStmtId,
    join_param_bodies: ?*const JoinParamBodies,
    rc_mask: u64,
    has_held_views: bool,
    sites: *std.ArrayList(FieldDeathSite),
) Error!void {
    if (param_body) |body| try appendBodyFieldDeath(gpa, future_fields, body, rc_mask, sites);
    if (definition) |def_stmt| {
        if (body_clone.linearNextOrNull(store.getCFStmtImmediate(def_stmt).*)) |next| {
            const later = future_fields.observed(next);
            const dead = rc_mask & ~later;
            if ((later != 0 or has_held_views) and dead != 0) try sites.append(gpa, .{ .point = .{ .stmt = def_stmt, .edge = .after }, .mask = dead });
        }
    }
    var prologue_stmts = collections.DenseMap(LIR.CFStmtId, void).init(gpa);
    defer prologue_stmts.deinit();
    if (param_prologue_start) |start_stmt| {
        if (definition) |def_stmt| {
            var cursor = start_stmt;
            while (cursor != def_stmt) {
                try prologue_stmts.put(cursor, {});
                cursor = body_clone.linearNextOrNull(store.getCFStmtImmediate(cursor).*) orelse break;
            }
        }
    }
    var read_it = reads.constIterator();
    while (read_it.next()) |read| {
        const stmt_id = read.key_ptr.*;
        if (definition) |def_stmt| if (stmt_id == def_stmt) continue;
        if (prologue_stmts.contains(stmt_id)) continue;
        const stmt = store.getCFStmtImmediate(stmt_id).*;
        // Past a write of the container itself the observations are of the
        // value it writes, whose own fields the write supplies afresh.
        if (stmt == .set_local and stmt.set_local.target == local) continue;
        const next = body_clone.linearNextOrNull(stmt) orelse continue;
        const later = future_fields.observed(next);
        const dead = rc_mask & ~later;
        if ((later == 0 and !has_held_views) or (dead & read.value_ptr.bit) == 0) continue;
        try sites.append(gpa, .{ .point = .{ .stmt = stmt_id, .edge = .after }, .mask = dead });
    }
    for (future_fields.nodes.items) |node| {
        if (node.observed == 0 and !has_held_views) continue;
        const dead = rc_mask & ~node.observed;
        if (dead == 0) continue;
        for (future_fields.predecessorsOf(graph, node.stmt)) |edge| {
            if (!isControlSplit(store, edge.source)) continue;
            if ((future_fields.observed(edge.source) & dead) == 0) continue;
            try sites.append(gpa, .{ .point = .{ .stmt = node.stmt, .edge = .entry }, .mask = dead });
            break;
        }
    }
    if (join_param_bodies) |map| {
        var next_node = map.firstNode(local);
        while (next_node.get()) |node_index| {
            const node = map.nodes.items[node_index];
            try appendBodyFieldDeath(gpa, future_fields, node.body, rc_mask, sites);
            next_node = node.next;
        }
    }
}

test "dynamic prologue tail defers field deaths past explicit-descriptor param table reads" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();

    const prefix_desc = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const full_desc = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const record_desc = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const record = try store.addLocal(.{
        .layout_idx = .opaque_ptr,
        .dyn = .{ .desc = record_desc, .storage = .param },
    });
    const table = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const f1_read = try store.addLocal(.{ .layout_idx = .str });

    const ret_stmt = try store.addCFStmt(.{ .ret = .{ .value = f1_read } }, .test_fixture);
    const read_f1 = try store.addCFStmt(.{ .assign_ref = .{
        .target = f1_read,
        .op = .field(record, 2),
        .next = ret_stmt,
    } }, .test_fixture);
    const frame_alloc = try store.addCFStmt(.{ .dyn = .{
        .target = null,
        .data = try store.addStmtRow(LIR.DynOp, .frame_alloc),
        .next = read_f1,
    } }, .test_fixture);
    const assign_desc = try store.addCFStmt(.{ .assign_ref = .{
        .target = record_desc,
        .op = .local(full_desc),
        .next = frame_alloc,
    } }, .test_fixture);
    const table_stmt = try store.addCFStmt(.{ .dyn = .{
        .target = table,
        .data = try store.addStmtRow(LIR.DynOp, .{ .field_addr = .{
            .base = record,
            .desc = prefix_desc,
            .field_index = .{ .immediate = 0 },
        } }),
        .next = assign_desc,
    } }, .test_fixture);

    try std.testing.expectEqual(@as(?LIR.CFStmtId, frame_alloc), dynamicPrologueTail(&store, table_stmt, record));

    var joins = collections.DenseMap(u32, LIR.CFStmtId).init(gpa);
    defer joins.deinit();
    var reads = collections.DenseMap(LIR.CFStmtId, ReadKind).init(gpa);
    defer reads.deinit();
    try reads.put(table_stmt, .{ .bit = ~@as(u64, 0), .consuming = false });
    try reads.put(read_f1, .{ .bit = 4, .consuming = false });

    var solution: arc_solve.Solution = undefined;
    solution.sigs = &.{};
    var leaders = [_]u32{ 0, 1, 2, 3, 4, 5 };
    solution.leader = &leaders;
    solution.join_param = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(gpa, 6);
    defer solution.join_param.deinit(gpa);

    var future = FutureFields.init(gpa);
    defer future.deinit(gpa);
    const graph = try future.buildProcGraph(gpa, &store, &.{table_stmt}, &joins);
    try future.compute(gpa, &store, &solution, record, graph, &reads, &.{}, null);

    var sites: std.ArrayList(FieldDeathSite) = .empty;
    defer sites.deinit(gpa);
    // Bit 2 (field 1) and bit 4 (field 2) are RC; only bit 4 is read after the prologue.
    try collectFieldDeaths(gpa, &store, &future, graph, record, &reads, frame_alloc, table_stmt, null, null, 2 | 4, false, &sites);
    try std.testing.expectEqual(@as(usize, 1), sites.items.len);
    try std.testing.expectEqual(FieldDeathPoint{ .stmt = frame_alloc, .edge = .after }, sites.items[0].point);
    try std.testing.expectEqual(@as(u64, 2), sites.items[0].mask);
}

/// The fields of a container received where `body` begins that nothing
/// observes from there on, while something still observes the container.
fn appendBodyFieldDeath(
    gpa: Allocator,
    future_fields: *const FutureFields,
    body: LIR.CFStmtId,
    rc_mask: u64,
    sites: *std.ArrayList(FieldDeathSite),
) Error!void {
    const later = future_fields.observed(body);
    const dead = rc_mask & ~later;
    if (later != 0 and dead != 0) try sites.append(gpa, .{ .point = .{ .stmt = body, .edge = .entry }, .mask = dead });
}

/// A statement that gives a receiver one unit of every field of the
/// container being solved, or of a struct read out of it: an owned
/// direct-call position, a borrowed one whose callee's owned variant takes a
/// field, or an owned binding of the value (at position zero).
const SolvedMoveSite = struct {
    stmt: LIR.CFStmtId,
    /// The statement after it.
    next: LIR.CFStmtId,
    position: u8,
    /// The local whose value moves.
    value: LIR.LocalId,
    /// Set when that value is a struct read out of the container.
    part: ?MoveSite.Part = null,
    /// The part moves at its read, whose binding owns it.
    at_read: bool = false,
    /// The position is borrowed: only the callee's owned variant, which ARC
    /// demands at this site, receives the container.
    owned_variant: bool = false,
    /// The container's fields the receiver takes a unit of.
    received: u64 = ~@as(u64, 0),
    /// The container's fields nothing observes after the statement.
    mask: u64 = 0,
};

/// Whether `operand` is the container `local` as one value: the container
/// itself or a borrowed pure same-value alias of it. A view container is
/// named by every local of its view.
fn namesContainer(analysis: *const Analysis, local: LIR.LocalId, view: bool, operand: LIR.LocalId) bool {
    if (operand == local) return true;
    const index = @backingInt(operand);
    return switch (analysis.state[index]) {
        .transparent_alias => !view and analysis.alias_root.get(index) == @backingInt(local),
        .view => view and analysis.view_head.get(index) == @backingInt(local),
        .unknown, .ineligible, .candidate => false,
    };
}

/// The whole move `stmt_id` makes of the container `local`, if any: a direct
/// call that receives it under an owned parameter of the callee's solved
/// signature, or under a borrowed one whose owned variant takes a field
/// (`param_benefits`), when exactly one argument names the container, or an
/// owned same-value binding of it.
fn wholeMoveSite(
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    analysis: *const Analysis,
    param_benefits: []const arc_sig.ParamMask,
    local: LIR.LocalId,
    view: bool,
    stmt_id: LIR.CFStmtId,
) ?SolvedMoveSite {
    const whole_use = store.getCFStmtImmediate(stmt_id);
    if (whole_use.* == .assign_ref) {
        const bind = whole_use.assign_ref;
        if (bind.op.kind != .local or bind.target == local or solution.isBorrowed(bind.target)) return null;
        if (!namesContainer(analysis, local, view, bind.op.source)) return null;
        return .{ .stmt = stmt_id, .next = bind.next, .position = 0, .value = local };
    }
    if (whole_use.* == .assign_struct) {
        // A fresh aggregate owns what it stores, so the field holding the
        // container receives it whole like an owned call position.
        const build = whole_use.assign_struct;
        if (build.target == local) return null;
        const fields = store.getLocalSpan(build.fields);
        var found: ?SolvedMoveSite = null;
        for (0..GuardedList.borrowLen(fields)) |position| {
            if (!namesContainer(analysis, local, view, GuardedList.at(fields, position))) continue;
            if (found != null) return null;
            found = .{ .stmt = stmt_id, .next = build.next, .position = std.math.cast(u8, position) orelse return null, .value = local };
        }
        return found;
    }
    if (whole_use.* != .assign_call) return null;
    const stmt = whole_use.assign_call;
    if (stmt.target == local) return null;
    const args = store.getLocalSpan(stmt.args);
    const sig = solution.sigOf(stmt.proc);
    var found: ?SolvedMoveSite = null;
    for (0..GuardedList.borrowLen(args)) |position| {
        const arg = GuardedList.at(args, position);
        if (!namesContainer(analysis, local, view, arg)) continue;
        if (found != null or position >= arc_sig.tracked_param_count) return null;
        const owned_variant = sig.paramMode(position) != .owned;
        if (owned_variant and (solution.isPinnedProc(stmt.proc) or (param_benefits[@backingInt(stmt.proc)] & arc_sig.paramBit(position).?) == 0)) return null;
        found = .{ .stmt = stmt_id, .next = stmt.next, .position = @intCast(position), .value = local, .owned_variant = owned_variant };
    }
    return found;
}

/// Whether the struct `value`, which holds the container's fields in `mask`,
/// can give some of them up where it moves while the container keeps others.
fn partMoves(store: *const LirStore, layouts: *const layout_mod.Store, mask: u64, value: LIR.LocalId) bool {
    return @popCount(mask) > 1 and ProductFields.of(store, layouts, value) != null;
}

/// Whether `stmt` is a direct call whose solved signature borrows `position`.
fn isBorrowedCallPosition(store: *const LirStore, solution: *const arc_solve.Solution, stmt: LIR.CFStmtId, position: u8) bool {
    const node = store.getCFStmtImmediate(stmt);
    return node.* == .assign_call and solution.sigOf(node.assign_call.proc).paramMode(position) == .borrowed;
}

const OperandSite = struct {
    stmt: LIR.CFStmtId,
    /// The statement after the operand's.
    next: LIR.CFStmtId,
    position: u8,
    bit: u64,
};

/// A field read committed as an alias of an earlier read of the same slots
/// whose take holds the field's unit.
const RereadAlias = struct {
    target: LIR.LocalId,
    representative: LIR.LocalId,
};

/// Whether a read of a container can be solved as an alias of another read
/// of the same slots, or, as `representative`, stand for one: a plain read of
/// the container itself that binds a single stored unit. A representative
/// binds its target once, so its rereads name one value. A reread rewrites
/// only its own definition, so its target may have others, provided it holds
/// a unit of its own: a borrowed binding's lenders are the solve's, which
/// the rewrite can retarget only for a binding defined once that no merged
/// borrow, whose anchors stay the solved ones, reads through. Adopting a
/// borrowed reread moves it into its representative's liveness group and
/// re-resolves the group it leaves through single lender chains, so its
/// liveness group must hold no borrow anchored on several lenders
/// (`multi_anchor_groups`, indexed by leader). Struct and
/// tag-union reads are views or projections, which canonicalize through
/// their own representatives.
fn rereadCandidate(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    solution: *const arc_solve.Solution,
    multi_anchor_groups: *const std.bit_set.DynamicBitSetUnmanaged,
    read: Read,
    bit: u64,
    view_demanded: bool,
    representative: bool,
) bool {
    if (bit == 0 or read.view or read.through != .none or view_demanded) return false;
    const target_index = @backingInt(read.target);
    const bound_once = !solution.multiple_definitions.isSet(target_index) and !solution.isJoinParam(read.target);
    if (representative) {
        // Only a read solved owned can take its field.
        if (!bound_once or solution.isBorrowed(read.target)) return false;
    } else if (solution.isBorrowed(read.target)) {
        if (!bound_once or solution.isMergeLender(read.target)) return false;
        const leader = @backingInt(solution.leaderOf(read.target));
        if (leader < multi_anchor_groups.capacity() and multi_anchor_groups.isSet(leader)) return false;
    }
    return switch (layouts.getLayout(store.getLocal(read.target).layout_idx).tag) {
        .scalar, .box, .box_of_zst, .list, .list_of_zst, .erased_callable => true,
        .struct_, .closure, .zst, .tag_union, .ptr, .hole, .dynamic => false,
    };
}

/// The operand reads of each local, as a receipt sees them.
const OperandReads = struct {
    /// The reads that can take the local's unit or keep it past the statement.
    holding: []u32,
    /// The other reads of refcounted locals, by statements that only look at
    /// them: a call that borrows the local, or a low-level that neither keeps
    /// nor consumes it, with a result that holds nothing of it, or a read of a
    /// field of it. A read that needs nothing past the bytes the local itself
    /// holds, such as a list's length, is in neither: those stay as they were
    /// whatever becomes of the value.
    looks: std.ArrayList(Look) = .empty,
    /// Whether `looks` is in order.
    sorted: bool = false,

    const Look = struct {
        local: LIR.LocalId,
        stmt: LIR.CFStmtId,
        /// The binding of a field read that borrows the field, whose own reads
        /// look at the local too. A read that binds the field owned gives it a
        /// unit of its own.
        view: collections.OptionalId(LIR.LocalId) = .none,

        fn lessThan(_: void, lhs: Look, rhs: Look) bool {
            if (lhs.local != rhs.local) return @backingInt(lhs.local) < @backingInt(rhs.local);
            return @backingInt(lhs.stmt) < @backingInt(rhs.stmt);
        }

        fn compareLocal(local: LIR.LocalId, item: Look) std.math.Order {
            return std.math.order(@backingInt(local), @backingInt(item.local));
        }
    };

    fn deinit(self: *OperandReads, gpa: Allocator) void {
        gpa.free(self.holding);
        self.looks.deinit(gpa);
    }

    /// The statements that only look at `local`. Every read is noted before
    /// the first question.
    fn looksAt(self: *OperandReads, local: LIR.LocalId) []const Look {
        if (!self.sorted) {
            std.mem.sort(Look, self.looks.items, {}, Look.lessThan);
            self.sorted = true;
        }
        const range = std.sort.equalRange(Look, self.looks.items, local, Look.compareLocal);
        return self.looks.items[range[0]..range[1]];
    }

    /// Move the reads by which `stmt` only looks at a local out of `holding`.
    fn noteLooks(self: *OperandReads, gpa: Allocator, store: *const LirStore, layouts: *const layout_mod.Store, solution: *const arc_solve.Solution, rc_local: []const bool, stmt_id: LIR.CFStmtId) Error!void {
        switch (store.getCFStmtImmediate(stmt_id).*) {
            .assign_call => |call| {
                const sig = solution.sigOf(call.proc);
                if (sig.ret_mode == .borrowed and rc_local[@backingInt(call.target)]) return;
                const args = store.getLocalSpan(call.args);
                for (0..@min(GuardedList.borrowLen(args), arc_sig.tracked_param_count)) |position| {
                    if (sig.paramMode(position) == .borrowed) try self.look(gpa, rc_local, GuardedList.at(args, position), stmt_id);
                }
            },
            .assign_low_level => |op| {
                if (rc_local[@backingInt(op.target)]) return;
                const effect = store.stmtRow(op.rc_effect);
                const holds = effect.consume_args | effect.retain_args;
                const args = store.getLocalSpan(op.args);
                const representation = op.op.representationArgs();
                for (0..@min(GuardedList.borrowLen(args), 64)) |position| {
                    if ((holds >> @intCast(position)) & 1 != 0) continue;
                    const arg = GuardedList.at(args, position);
                    if ((representation >> @intCast(position)) & 1 == 0 or !isClosedList(store, layouts, arg)) {
                        try self.look(gpa, rc_local, arg, stmt_id);
                    } else if (rc_local[@backingInt(arg)]) {
                        self.holding[@backingInt(arg)] -= 1;
                    }
                }
            },
            .assign_ref => |assign| {
                if (assign.op.kind == .local) return;
                if (arc_solve.readsOnlyInlineRepresentation(store, layouts, assign.op, assign.target)) {
                    if (rc_local[@backingInt(assign.op.source)]) self.holding[@backingInt(assign.op.source)] -= 1;
                    return;
                }
                if (!rc_local[@backingInt(assign.target)]) return self.look(gpa, rc_local, assign.op.source, stmt_id);
                if (assign.op.kind != .field or !rc_local[@backingInt(assign.op.source)]) return;
                if (solution.isJoinParam(assign.target)) return;
                if (solution.multiple_definitions.isSet(@backingInt(assign.target)) and solution.isBorrowed(assign.target)) return;
                self.holding[@backingInt(assign.op.source)] -= 1;
                try self.looks.append(gpa, .{
                    .local = assign.op.source,
                    .stmt = stmt_id,
                    .view = if (solution.isBorrowed(assign.target)) .some(assign.target) else .none,
                });
            },
            .init_uninitialized,
            .assign_literal,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .debug,
            .expect,
            .expect_err,
            .dyn,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => {},
        }
    }

    fn look(self: *OperandReads, gpa: Allocator, rc_local: []const bool, local: LIR.LocalId, stmt: LIR.CFStmtId) Error!void {
        if (!rc_local[@backingInt(local)]) return;
        self.holding[@backingInt(local)] -= 1;
        try self.looks.append(gpa, .{ .local = local, .stmt = stmt });
    }
};

/// Whether `local` holds a list by its address, length and capacity. A dynamic
/// list is read through its address instead.
fn isClosedList(store: *const LirStore, layouts: *const layout_mod.Store, local: LIR.LocalId) bool {
    const tag = layouts.getLayout(store.getLocal(local).layout_idx).tag;
    return tag == .list or tag == .list_of_zst;
}

/// The binding whose one holding read takes the unit `local` was bound with:
/// `local` itself, or the last of the pure aliases that carry the unit on, each
/// the only holding read of the one before. Null where some binding on the way
/// has another such read or another definition.
fn soleOperandCarrier(
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    operand_reads: *const OperandReads,
    carrying_stmt: []const OptionalU32,
    local: LIR.LocalId,
) ?LIR.LocalId {
    var carrier = local;
    while (true) {
        if (operand_reads.holding[@backingInt(carrier)] != 1) return null;
        if (solution.multiple_definitions.isSet(@backingInt(carrier)) or solution.isJoinParam(carrier)) return null;
        const stmt = store.getCFStmtImmediate(@fromBackingInt(carrying_stmt[@backingInt(carrier)].get() orelse return null));
        if (stmt.* != .assign_ref) return carrier;
        carrier = stmt.assign_ref.target;
    }
}

/// Whether nothing looks at `local`'s value, under that name, one its unit
/// moved on to, or a view of a part of it, once `call_stmt` has taken it: no
/// path from the call reads one of those names before `definition` binds
/// `local` again.
fn unreadAfterCall(
    gpa: Allocator,
    store: *const LirStore,
    dominance: *ComponentDominance,
    operand_reads: *OperandReads,
    carrying_stmt: []const OptionalU32,
    local: LIR.LocalId,
    definition: LIR.CFStmtId,
    call_stmt: LIR.CFStmtId,
) Error!bool {
    var reads = std.ArrayList(LIR.CFStmtId).empty;
    defer reads.deinit(gpa);
    var views = std.ArrayList(LIR.LocalId).empty;
    defer views.deinit(gpa);
    var carrier = local;
    while (true) {
        try views.append(gpa, carrier);
        const stmt = store.getCFStmtImmediate(@fromBackingInt(carrying_stmt[@backingInt(carrier)].get().?));
        if (stmt.* != .assign_ref) break;
        carrier = stmt.assign_ref.target;
    }
    const names = views.items.len;
    var index: usize = 0;
    while (index < views.items.len) : (index += 1) {
        const view = views.items[index];
        if (index >= names and operand_reads.holding[@backingInt(view)] != 0) return false;
        for (operand_reads.looksAt(view)) |look| {
            try reads.append(gpa, look.stmt);
            if (look.view.get()) |part| try views.append(gpa, part);
        }
    }
    // The call reads it too, where a loop comes back to it.
    try reads.append(gpa, call_stmt);
    // The call can look at the value in one position and take it in another.
    const args = store.getLocalSpan(store.getCFStmtImmediate(call_stmt).assign_call.args);
    var passed: usize = 0;
    for (0..GuardedList.borrowLen(args)) |position| passed += @intFromBool(GuardedList.at(args, position) == carrier);
    if (passed != 1) return false;
    return !try dominance.reachesAny(gpa, call_stmt, definition, reads.items);
}

/// A direct call that returns the unit `projection` takes out of a field, on
/// the outcomes that restitute the argument. The solve ends the field's
/// observations at the restoring edges of every receipt, so a solve commits
/// only when each receipt's projection is the take its edges undo.
const FieldRestitution = struct {
    call_arg: CallArg,
    projection: LIR.CFStmtId,
    switch_stmt: LIR.CFStmtId,
    field_mask: u64,
    outcomes: arc_sig.OutcomeSpan,
};

fn restoredFieldMaskForBranch(
    solution: *const arc_solve.Solution,
    restorations: []const FieldRestitution,
    switch_stmt: LIR.CFStmtId,
    value: u64,
) u64 {
    var restored: u64 = 0;
    for (restorations) |receipt| {
        if (receipt.switch_stmt != switch_stmt) continue;
        const position_bit = arc_sig.paramBit(receipt.call_arg.position).?;
        const outcomes = solution.sigTable().outcomesOf(.{ .outcomes = receipt.outcomes });
        const mask = arc_sig.outcomeMaskForValue(outcomes, value) orelse continue;
        if ((mask & position_bit) != 0) restored |= receipt.field_mask;
    }
    return restored;
}

fn restoredFieldMaskForDefault(
    solution: *const arc_solve.Solution,
    store: *const LirStore,
    restorations: []const FieldRestitution,
    switch_stmt: LIR.CFStmtId,
) u64 {
    const branches = store.getCFSwitchBranches(store.getCFStmtImmediate(switch_stmt).switch_stmt.branches);
    var restored: u64 = 0;
    for (restorations) |receipt| {
        if (receipt.switch_stmt != switch_stmt) continue;
        const position_bit = arc_sig.paramBit(receipt.call_arg.position).?;
        const outcomes = solution.sigTable().outcomesOf(.{ .outcomes = receipt.outcomes });
        const mask = arc_sig.defaultOutcomeMask(outcomes, branches) orelse continue;
        if ((mask & position_bit) != 0) restored |= receipt.field_mask;
    }
    return restored;
}

/// Exact dominance of the statement graph, computed once for all projection
/// queries. A synthetic entry reaches every procedure body. Reverse-postorder
/// immediate-dominator iteration handles shared successors and cycles; tree
/// intervals then answer each query in constant time.
const StatementDominance = struct {
    /// Preorder entry time in the dominator tree; absent for a node the
    /// entry does not reach.
    enter: []OptionalU32,
    /// Exit time in the dominator tree, written for exactly the nodes with
    /// an entry time and read only for them.
    leave: collections.WriteFirstSlice(u32),
    /// The graph's successors in compressed-row form, for queries that walk
    /// paths rather than the dominator tree.
    succ_starts: []u32,
    succs: []u32,

    const Edge = struct { from: u32, to: u32 };
    const Frame = struct { node: u32, edge: OptionalU32 };

    fn initGraph(gpa: Allocator, count: usize, entry: u32, edges: []const Edge) Error!StatementDominance {
        const succ_starts = try gpa.alloc(u32, count + 1);
        errdefer gpa.free(succ_starts);
        @memset(succ_starts, 0);
        for (edges) |edge| succ_starts[edge.from + 1] += 1;
        for (1..count + 1) |index| succ_starts[index] += succ_starts[index - 1];
        const succs = try gpa.alloc(u32, edges.len);
        errdefer gpa.free(succs);
        {
            const fill = try gpa.dupe(u32, succ_starts[0..count]);
            defer gpa.free(fill);
            for (edges) |edge| {
                succs[fill[edge.from]] = edge.to;
                fill[edge.from] += 1;
            }
        }
        // Chain heads, read before their first push: every node's chain
        // starts empty.
        const outgoing = try denseIndexColumn(gpa, count);
        defer gpa.free(outgoing);
        const incoming = try denseIndexColumn(gpa, count);
        defer gpa.free(incoming);
        const next_out = try gpa.alloc(OptionalU32, edges.len);
        defer gpa.free(next_out);
        const next_in = try gpa.alloc(OptionalU32, edges.len);
        defer gpa.free(next_in);
        for (edges, 0..) |edge, index| {
            next_out[index] = outgoing[edge.from];
            outgoing[edge.from] = .some(@intCast(index));
            next_in[index] = incoming[edge.to];
            incoming[edge.to] = .some(@intCast(index));
        }
        // Reverse-postorder rank per node, absent until the walk discovers it.
        const order = try denseIndexColumn(gpa, count);
        defer gpa.free(order);
        var postorder = std.ArrayList(u32).empty;
        defer postorder.deinit(gpa);
        var frames = std.ArrayList(Frame).empty;
        defer frames.deinit(gpa);
        order[entry] = .some(0);
        try frames.append(gpa, .{ .node = entry, .edge = outgoing[entry] });
        while (frames.items.len != 0) {
            const frame = &frames.items[frames.items.len - 1];
            if (frame.edge.get()) |edge_index| {
                frame.edge = next_out[edge_index];
                const child = edges[edge_index].to;
                if (order[child] != .none) continue;
                order[child] = .some(0);
                try frames.append(gpa, .{ .node = child, .edge = outgoing[child] });
            } else {
                try postorder.append(gpa, frame.node);
                _ = frames.pop();
            }
        }
        std.mem.reverse(u32, postorder.items);
        for (postorder.items, 0..) |node, index| order[node] = .some(@intCast(index));
        // Immediate dominators, absent until solved.
        const idom = try denseIndexColumn(gpa, count);
        defer gpa.free(idom);
        idom[entry] = .some(entry);
        var changed = true;
        while (changed) {
            changed = false;
            for (postorder.items[1..]) |node| {
                var parent: OptionalU32 = .none;
                var edge_cursor = incoming[node];
                while (edge_cursor.get()) |edge_index| : (edge_cursor = next_in[edge_index]) {
                    const predecessor = edges[edge_index].from;
                    if (idom[predecessor] == .none) continue;
                    const current = parent.get() orelse {
                        parent = .some(predecessor);
                        continue;
                    };
                    var left = current;
                    var other = predecessor;
                    while (left != other) {
                        if (order[left].get().? > order[other].get().?) {
                            left = idom[left].get().?;
                        } else {
                            other = idom[other].get().?;
                        }
                    }
                    parent = .some(left);
                }
                std.debug.assert(parent != .none);
                if (idom[node] != parent) {
                    idom[node] = parent;
                    changed = true;
                }
            }
        }
        // Reuse the node columns as first-child and next-sibling links for
        // the solved dominator tree. Unreachable nodes retain no interval.
        @memset(outgoing, .none);
        @memset(incoming, .none);
        for (postorder.items[1..]) |node| {
            const parent = idom[node].get().?;
            incoming[node] = outgoing[parent];
            outgoing[parent] = .some(node);
        }
        const enter = try denseIndexColumn(gpa, count);
        errdefer gpa.free(enter);
        var leave = try collections.WriteFirstSlice(u32).init(gpa, count);
        errdefer leave.deinit(gpa);
        var clock: u32 = 0;
        enter[entry] = .some(clock);
        clock += 1;
        try frames.append(gpa, .{ .node = entry, .edge = outgoing[entry] });
        while (frames.items.len != 0) {
            const frame = &frames.items[frames.items.len - 1];
            if (frame.edge.get()) |child| {
                frame.edge = incoming[child];
                enter[child] = .some(clock);
                clock += 1;
                try frames.append(gpa, .{ .node = child, .edge = outgoing[child] });
            } else {
                leave.set(frame.node, clock);
                _ = frames.pop();
            }
        }
        return .{ .enter = enter, .leave = leave, .succ_starts = succ_starts, .succs = succs };
    }

    fn deinit(self: *StatementDominance, gpa: Allocator) void {
        gpa.free(self.enter);
        self.leave.deinit(gpa);
        gpa.free(self.succ_starts);
        gpa.free(self.succs);
    }

    fn dominates(self: StatementDominance, dominator: LIR.CFStmtId, target: LIR.CFStmtId) bool {
        return self.dominatesNode(@backingInt(dominator), @backingInt(target));
    }

    /// A node the entry does not reach runs on no path, so it dominates
    /// nothing and nothing dominates it.
    fn dominatesNode(self: StatementDominance, a: u32, b: u32) bool {
        const a_enter = self.enter[a].get() orelse return false;
        const b_enter = self.enter[b].get() orelse return false;
        return a_enter <= b_enter and b_enter < self.leave.get(a);
    }

    fn successorsOf(self: StatementDominance, node: u32) []const u32 {
        return self.succs[self.succ_starts[node]..self.succ_starts[node + 1]];
    }

    /// The nodes some path from `from` reaches after running through one of
    /// `writes` without passing `from` again, written to `after_write`. A
    /// statement dominated by `from` can still observe a value such a write
    /// stored after `from` ran. `reached` and `stack` are scratch; both bit
    /// sets must hold this graph's node count.
    fn afterWrites(self: StatementDominance, gpa: Allocator, from: u32, writes: []const u32, reached: *std.bit_set.DynamicBitSetUnmanaged, after_write: *std.bit_set.DynamicBitSetUnmanaged, stack: *std.ArrayList(u32)) Error!void {
        reached.unsetAll();
        after_write.unsetAll();
        stack.clearRetainingCapacity();
        // Every node a path leaving `from` reaches before re-entering it.
        reached.set(from);
        for (self.successorsOf(from)) |next| {
            if (reached.isSet(next)) continue;
            reached.set(next);
            try stack.append(gpa, next);
        }
        while (stack.pop()) |node| {
            for (self.successorsOf(node)) |next| {
                if (reached.isSet(next)) continue;
                reached.set(next);
                try stack.append(gpa, next);
            }
        }
        // Every node a path leaving one of those writes reaches, again
        // without passing `from`.
        after_write.set(from);
        for (writes) |write| {
            if (!reached.isSet(write) or after_write.isSet(write)) continue;
            after_write.set(write);
            try stack.append(gpa, write);
        }
        while (stack.pop()) |node| {
            for (self.successorsOf(node)) |next| {
                if (after_write.isSet(next)) continue;
                after_write.set(next);
                try stack.append(gpa, next);
            }
        }
    }

    fn nodeCount(self: StatementDominance) usize {
        return self.succ_starts.len - 1;
    }
};

/// The rebind sets of one ownership root's earlier reads, each memoized by
/// its read statement while the root's later reads are compared against it,
/// so a root with many reads costs one walk of its component per earlier
/// read rather than one per pair of reads.
const RebindMemo = struct {
    slots: std.AutoHashMapUnmanaged(u32, u32) = .empty,
    sets: std.ArrayList(std.bit_set.DynamicBitSetUnmanaged) = .empty,
    used: usize = 0,
    reached: std.bit_set.DynamicBitSetUnmanaged = .{},
    stack: std.ArrayList(u32) = .empty,

    /// Forget every memoized read; the sets keep their storage.
    fn reset(self: *RebindMemo) void {
        self.slots.clearRetainingCapacity();
        self.used = 0;
    }

    fn deinit(self: *RebindMemo, gpa: Allocator) void {
        self.slots.deinit(gpa);
        for (self.sets.items) |*set| set.deinit(gpa);
        self.sets.deinit(gpa);
        self.reached.deinit(gpa);
        self.stack.deinit(gpa);
    }
};

/// The control-flow successors of one statement: its structural successors,
/// with a join's body entered only through the jumps that name the join.
/// `joins` lists every join statement of the graph by join identity; a jump
/// to an identity declared by several joins has an edge to each body.
fn appendControlFlowSuccessors(
    store: *const LirStore,
    successors: *std.ArrayList(LIR.CFStmtId),
    stmt_id: LIR.CFStmtId,
    joins: *const JoinBodies,
    gpa: Allocator,
) Error!void {
    try body_clone.appendSuccessorsInOrder(store, successors, stmt_id, gpa, .{ .join_body = false });
    const stmt = store.getCFStmtImmediate(stmt_id);
    if (stmt.* != .jump) return;
    var next_entry = joins.heads.get(@backingInt(stmt.jump.target));
    while (next_entry) |entry| : (next_entry = joins.entries.items[entry].next.get()) {
        try successors.append(gpa, joins.entries.items[entry].body);
    }
}

/// Every join statement of a statement set, indexed by join identity.
const JoinBodies = struct {
    const Entry = struct { body: LIR.CFStmtId, next: OptionalU32 };
    heads: std.AutoHashMapUnmanaged(u32, u32) = .empty,
    entries: std.ArrayList(Entry) = .empty,

    fn collect(self: *JoinBodies, gpa: Allocator, store: *const LirStore, stmts: []const LIR.CFStmtId) Error!void {
        for (stmts) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* != .join) continue;
            const head = try self.heads.getOrPut(gpa, @backingInt(stmt.join.id));
            const next: OptionalU32 = if (head.found_existing) .some(head.value_ptr.*) else .none;
            try self.entries.append(gpa, .{ .body = stmt.join.body, .next = next });
            head.value_ptr.* = @intCast(self.entries.items.len - 1);
        }
    }

    fn clear(self: *JoinBodies) void {
        self.heads.clearRetainingCapacity();
        self.entries.clearRetainingCapacity();
    }

    fn deinit(self: *JoinBodies, gpa: Allocator) void {
        self.heads.deinit(gpa);
        self.entries.deinit(gpa);
    }
};

/// A statement's place in its component's dominator tree: it dominates the
/// statements whose `enter` lies in `[enter, leave)`.
const DominatorInterval = struct {
    component: u32,
    enter: u32,
    leave: u32,
};

/// A read that may be solved as an alias of an earlier read of the same
/// slots, with its place in the dominator tree.
const RereadSite = struct {
    read_index: u32,
    interval: DominatorInterval,
};

/// Orders rereadable reads into groups that may name one value (the same
/// slots of the same container, bound to the same layout, in one dominator
/// tree), each in dominator-tree preorder.
const RereadOrder = struct {
    store: *const LirStore,
    reads: []const Read,

    fn sameGroup(self: RereadOrder, a: RereadSite, b: RereadSite) bool {
        const left = self.reads[a.read_index];
        const right = self.reads[b.read_index];
        return left.slots.first == right.slots.first and left.slots.count == right.slots.count and
            self.store.getLocal(left.target).layout_idx == self.store.getLocal(right.target).layout_idx and
            a.interval.component == b.interval.component;
    }

    fn lessThan(self: RereadOrder, a: RereadSite, b: RereadSite) bool {
        const left = self.reads[a.read_index];
        const right = self.reads[b.read_index];
        if (left.slots.first != right.slots.first) return left.slots.first < right.slots.first;
        if (left.slots.count != right.slots.count) return left.slots.count < right.slots.count;
        const left_layout = @backingInt(self.store.getLocal(left.target).layout_idx);
        const right_layout = @backingInt(self.store.getLocal(right.target).layout_idx);
        if (left_layout != right_layout) return left_layout < right_layout;
        if (a.interval.component != b.interval.component) return a.interval.component < b.interval.component;
        return a.interval.enter < b.interval.enter;
    }
};

/// Statement dominance from a synthetic entry for every procedure body, solved
/// separately for each component of procedures that reach a common statement,
/// on its first query. The graph is the control-flow graph: a join's body is
/// entered through the jumps that name it, so a statement of the join's
/// remainder dominates the body when every jump runs after it. Every path
/// from the entry to a statement starts at the body of a procedure reaching
/// that statement and stays among statements that procedure reaches, all of
/// which lie in the statement's component. A statement therefore dominates
/// only statements of its own component, and the component's graph answers
/// every query exactly as the whole store's would.
const ComponentDominance = struct {
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    /// Union-find over procedures; a statement reached by two procedures
    /// unites them.
    proc_parent: []u32,
    /// First procedure (in procedure order) reaching each statement.
    stmt_first_proc: []const OptionalU32,
    /// Index of each statement within its solved component's graph. Only
    /// components a projection query or a container read twice for one field
    /// reaches are solved, so few statements get one.
    dense: SparseIndexColumn = .{},
    /// Procedures grouped by component root, built with the first solve.
    component_offsets: []u32 = &.{},
    component_procs: []u32 = &.{},
    solved: std.AutoHashMapUnmanaged(u32, StatementDominance) = .empty,

    fn init(gpa: Allocator, store: *const LirStore, solution: *const arc_solve.Solution, stmt_first_proc: []const OptionalU32) Error!ComponentDominance {
        const proc_parent = try gpa.alloc(u32, store.procSpecCount());
        for (proc_parent, 0..) |*parent, index| parent.* = @intCast(index);
        return .{ .store = store, .solution = solution, .proc_parent = proc_parent, .stmt_first_proc = stmt_first_proc };
    }

    fn deinit(self: *ComponentDominance, gpa: Allocator) void {
        var it = self.solved.valueIterator();
        while (it.next()) |dominance| dominance.deinit(gpa);
        self.solved.deinit(gpa);
        gpa.free(self.component_procs);
        gpa.free(self.component_offsets);
        self.dense.deinit(gpa);
        gpa.free(self.proc_parent);
    }

    fn root(self: *ComponentDominance, proc: u32) u32 {
        var current = proc;
        while (self.proc_parent[current] != current) {
            self.proc_parent[current] = self.proc_parent[self.proc_parent[current]];
            current = self.proc_parent[current];
        }
        return current;
    }

    fn unite(self: *ComponentDominance, left: u32, right: u32) void {
        const a = self.root(left);
        const b = self.root(right);
        self.proc_parent[@max(a, b)] = @min(a, b);
    }

    fn dominates(self: *ComponentDominance, gpa: Allocator, dominator: LIR.CFStmtId, target: LIR.CFStmtId) Error!bool {
        const component = self.root(self.stmt_first_proc[@backingInt(target)].get().?);
        if (self.root(self.stmt_first_proc[@backingInt(dominator)].get().?) != component) return false;
        const slot = try self.solved.getOrPut(gpa, component);
        if (!slot.found_existing) {
            errdefer _ = self.solved.remove(component);
            slot.value_ptr.* = try self.solve(gpa, component);
        }
        return slot.value_ptr.dominatesNode(self.denseOf(dominator), self.denseOf(target));
    }

    /// The statement's component and its interval in that component's
    /// dominator tree, absent when no procedure body reaches it. A statement
    /// dominates exactly the statements of its component whose entry lies
    /// in its interval.
    fn interval(self: *ComponentDominance, gpa: Allocator, stmt: LIR.CFStmtId) Error!?DominatorInterval {
        const component = self.root(self.stmt_first_proc[@backingInt(stmt)].get().?);
        const slot = try self.solved.getOrPut(gpa, component);
        if (!slot.found_existing) {
            errdefer _ = self.solved.remove(component);
            slot.value_ptr.* = try self.solve(gpa, component);
        }
        const node = self.denseOf(stmt);
        const enter = slot.value_ptr.enter[node].get() orelse return null;
        return .{ .component = component, .enter = enter, .leave = slot.value_ptr.leave.get(node) };
    }

    /// Whether a path from `from` to `to` runs through one of `writes`
    /// without passing `from` again (see `StatementDominance.afterWrites`).
    /// Writes outside the two statements' component lie on no such path.
    /// `memo` holds the set computed for `from` across the queries of one
    /// root's reads; the caller resets it when it moves to another root.
    fn rebindOnPath(self: *ComponentDominance, gpa: Allocator, memo: *RebindMemo, from: LIR.CFStmtId, to: LIR.CFStmtId, writes: []const LIR.CFStmtId, dense_writes: *std.ArrayList(u32)) Error!bool {
        const component = self.root(self.stmt_first_proc[@backingInt(to)].get().?);
        if (self.root(self.stmt_first_proc[@backingInt(from)].get().?) != component) return false;
        const dominance = self.solved.getPtr(component) orelse dismantleInvariant("ARC dismantle asked about rebinds in a component it never solved");
        dense_writes.clearRetainingCapacity();
        for (writes) |write| {
            const write_index = @backingInt(write);
            const write_proc = self.stmt_first_proc[write_index].get() orelse continue;
            if (self.root(write_proc) != component) continue;
            try dense_writes.append(gpa, self.denseOf(write));
        }
        if (dense_writes.items.len == 0) return false;
        const from_dense = self.denseOf(from);
        const slot = try memo.slots.getOrPut(gpa, from_dense);
        if (!slot.found_existing) {
            if (memo.used == memo.sets.items.len) try memo.sets.append(gpa, .{});
            slot.value_ptr.* = @intCast(memo.used);
            memo.used += 1;
            const set = &memo.sets.items[slot.value_ptr.*];
            const count = dominance.nodeCount();
            try set.resize(gpa, count, false);
            try memo.reached.resize(gpa, count, false);
            try dominance.afterWrites(gpa, from_dense, dense_writes.items, &memo.reached, set, &memo.stack);
        }
        return memo.sets.items[slot.value_ptr.*].isSet(self.denseOf(to));
    }

    /// Whether some path from after `from` reaches one of `targets`, statements
    /// of its procedure, without passing `stop`.
    fn reachesAny(self: *ComponentDominance, gpa: Allocator, from: LIR.CFStmtId, stop: LIR.CFStmtId, targets: []const LIR.CFStmtId) Error!bool {
        const component = self.root(self.stmt_first_proc[@backingInt(from)].get().?);
        const slot = try self.solved.getOrPut(gpa, component);
        if (!slot.found_existing) {
            errdefer _ = self.solved.remove(component);
            slot.value_ptr.* = try self.solve(gpa, component);
        }
        const graph = slot.value_ptr;
        const stop_node = self.denseOf(stop);
        var sought = collections.DenseMap(u32, void).init(gpa);
        defer sought.deinit();
        for (targets) |target| try sought.put(self.denseOf(target), {});
        var reached = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(gpa, graph.nodeCount());
        defer reached.deinit(gpa);
        var stack = std.ArrayList(u32).empty;
        defer stack.deinit(gpa);
        try stack.append(gpa, self.denseOf(from));
        while (stack.pop()) |node| {
            for (graph.successorsOf(node)) |next| {
                if (next == stop_node or reached.isSet(next)) continue;
                if (sought.contains(next)) return true;
                reached.set(next);
                try stack.append(gpa, next);
            }
        }
        return false;
    }

    /// The node of a statement in its solved component's graph.
    fn denseOf(self: *const ComponentDominance, stmt: LIR.CFStmtId) u32 {
        return self.dense.items[@backingInt(stmt)].get() orelse
            dismantleInvariant("ARC dismantle queried a statement outside every solved component");
    }

    fn solve(self: *ComponentDominance, gpa: Allocator, component: u32) Error!StatementDominance {
        const store = self.store;
        if (self.component_offsets.len == 0) try self.groupProcs(gpa);
        var stmts = std.ArrayList(LIR.CFStmtId).empty;
        defer stmts.deinit(gpa);
        const procs = self.component_procs[self.component_offsets[component]..self.component_offsets[component + 1]];
        for (procs) |proc| {
            for (self.solution.procStatements(@fromBackingInt(@intCast(proc)))) |stmt_id| {
                const dense = &self.dense.items[@backingInt(stmt_id)];
                if (dense.* != .none) continue;
                dense.* = .some(@intCast(stmts.items.len));
                try stmts.append(gpa, stmt_id);
            }
        }
        const entry: u32 = @intCast(stmts.items.len);
        var edges = std.ArrayList(StatementDominance.Edge).empty;
        defer edges.deinit(gpa);
        var successors = std.ArrayList(LIR.CFStmtId).empty;
        defer successors.deinit(gpa);
        var joins = JoinBodies{};
        defer joins.deinit(gpa);
        try joins.collect(gpa, store, stmts.items);
        for (stmts.items, 0..) |stmt_id, index| {
            successors.clearRetainingCapacity();
            try appendControlFlowSuccessors(store, &successors, stmt_id, &joins, gpa);
            for (successors.items) |next| try edges.append(gpa, .{ .from = @intCast(index), .to = self.denseOf(next) });
        }
        for (procs) |proc| {
            const body = store.getProcSpecImmediate(@fromBackingInt(@intCast(proc))).arcBody() orelse continue;
            try edges.append(gpa, .{ .from = entry, .to = self.denseOf(body) });
        }
        return StatementDominance.initGraph(gpa, stmts.items.len + 1, entry, edges.items);
    }

    fn groupProcs(self: *ComponentDominance, gpa: Allocator) Error!void {
        const proc_count = self.proc_parent.len;
        const offsets = try gpa.alloc(u32, proc_count + 1);
        errdefer gpa.free(offsets);
        @memset(offsets, 0);
        for (0..proc_count) |proc| offsets[self.root(@intCast(proc)) + 1] += 1;
        for (1..offsets.len) |index| offsets[index] += offsets[index - 1];
        const procs = try gpa.alloc(u32, proc_count);
        errdefer gpa.free(procs);
        const cursors = try gpa.dupe(u32, offsets[0..proc_count]);
        defer gpa.free(cursors);
        for (0..proc_count) |proc| {
            const component = self.root(@intCast(proc));
            procs[cursors[component]] = @intCast(proc);
            cursors[component] += 1;
        }
        const dense = try SparseIndexColumn.init(gpa, self.store.cfStmtCount());
        self.component_offsets = offsets;
        self.component_procs = procs;
        self.dense = dense;
    }
};

test "component dominance agrees with whole-store dominance across shared procedure statements" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(gpa, .u64);
    defer layouts.deinit();
    const value = try store.addLocal(.{ .layout_idx = .i64 });
    const frame = try store.addLocalSpan(&.{value});
    const literal = struct {
        fn add(s: *LirStore, target: LIR.LocalId, next: LIR.CFStmtId) Error!LIR.CFStmtId {
            return s.addCFStmt(.{ .assign_literal = .{
                .target = target,
                .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .i64 } },
                .next = next,
            } }, .test_fixture);
        }
    }.add;
    // Procedures 0 and 1 share a tail; procedure 2 shares nothing. An
    // unreachable statement points into the shared tail.
    const tail = try store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const shared = try literal(&store, value, tail);
    const left = try literal(&store, value, shared);
    const right = try literal(&store, value, shared);
    const branch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = value,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = left }}),
        .default_branch = right,
        .continuation = null,
    } }, .test_fixture);
    const bodies = [_]LIR.CFStmtId{
        try literal(&store, value, branch),
        try literal(&store, value, shared),
        try literal(&store, value, try store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture)),
    };
    _ = try literal(&store, value, left);
    for (bodies) |body| {
        _ = try store.addProcSpec(.{
            .identity = LIR.ProcIdentity.forTest(@intCast(store.procSpecCount())),
            .name = store.freshSyntheticSymbol(),
            .args = .empty(),
            .frame_locals = frame,
            .body = .some(body),
            .ret_layout = .i64,
        }, .none);
    }
    const rc = try gpa.alloc(bool, store.localCount());
    defer gpa.free(rc);
    @memset(rc, false);
    var solution = try arc_solve.solve(gpa, &store, &layouts, rc, &.{}, true);
    defer solution.deinit();

    const stmt_first_proc = try denseIndexColumn(gpa, store.cfStmtCount());
    defer gpa.free(stmt_first_proc);
    var components = try ComponentDominance.init(gpa, &store, &solution, stmt_first_proc);
    defer components.deinit(gpa);
    var edges = std.ArrayList(StatementDominance.Edge).empty;
    defer edges.deinit(gpa);
    var successors = std.ArrayList(LIR.CFStmtId).empty;
    defer successors.deinit(gpa);
    var joins = JoinBodies{};
    defer joins.deinit(gpa);
    for (0..store.procSpecCount()) |proc_index| {
        try joins.collect(gpa, &store, solution.procStatements(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index))))));
    }
    for (0..store.procSpecCount()) |proc_index| {
        const proc: u32 = @intCast(proc_index);
        for (solution.procStatements(@fromBackingInt(proc))) |stmt_id| {
            const index = @backingInt(stmt_id);
            if (stmt_first_proc[index].get()) |first| {
                components.unite(first, proc);
                continue;
            }
            stmt_first_proc[index] = .some(proc);
            successors.clearRetainingCapacity();
            try appendControlFlowSuccessors(&store, &successors, stmt_id, &joins, gpa);
            for (successors.items) |next| try edges.append(gpa, .{ .from = index, .to = @backingInt(next) });
        }
    }
    const entry: u32 = @intCast(store.cfStmtCount());
    for (bodies) |body| try edges.append(gpa, .{ .from = entry, .to = @backingInt(body) });
    var whole = try StatementDominance.initGraph(gpa, store.cfStmtCount() + 1, entry, edges.items);
    defer whole.deinit(gpa);
    try std.testing.expect(components.root(1) == components.root(0));
    try std.testing.expect(components.root(2) != components.root(0));
    var comparisons: usize = 0;
    for (0..store.cfStmtCount()) |a| {
        if (stmt_first_proc[a] == .none) continue;
        for (0..store.cfStmtCount()) |b| {
            if (stmt_first_proc[b] == .none) continue;
            const dominator: LIR.CFStmtId = @fromBackingInt(@intCast(a));
            const target: LIR.CFStmtId = @fromBackingInt(@intCast(b));
            try std.testing.expectEqual(whole.dominates(dominator, target), try components.dominates(gpa, dominator, target));
            comparisons += 1;
        }
    }
    try std.testing.expectEqual(@as(usize, 81), comparisons);
    try std.testing.expect(!try components.dominates(gpa, bodies[0], shared));
    try std.testing.expect(try components.dominates(gpa, branch, left));
}

test "statement dominance agrees with deleted-node reachability on every four-node graph" {
    const gpa = std.testing.allocator;
    // All directed edges between distinct nodes: includes diamonds, cycles,
    // irreducible loops, multiple entry successors, and unreachable regions.
    for (0..4096) |mask| {
        var edge_buffer: [12]StatementDominance.Edge = undefined;
        var edge_count: usize = 0;
        var bit: u4 = 0;
        for (0..4) |from| {
            for (0..4) |to| {
                if (from == to) continue;
                if (mask & (@as(usize, 1) << bit) != 0) {
                    edge_buffer[edge_count] = .{ .from = @intCast(from), .to = @intCast(to) };
                    edge_count += 1;
                }
                bit += 1;
            }
        }
        const edges = edge_buffer[0..edge_count];
        var dominance = try StatementDominance.initGraph(gpa, 4, 0, edges);
        defer dominance.deinit(gpa);
        for (0..4) |removed| {
            if (dominance.enter[removed] == .none) continue;
            var reachable: [4]bool = .{ removed != 0, false, false, false };
            var changed = true;
            while (changed) {
                changed = false;
                for (edges) |edge| {
                    if (edge.to != removed and reachable[edge.from] and !reachable[edge.to]) {
                        reachable[edge.to] = true;
                        changed = true;
                    }
                }
            }
            for (0..4) |target| {
                if (dominance.enter[target] == .none) continue;
                try std.testing.expectEqual(!reachable[target], dominance.dominates(
                    @fromBackingInt(@intCast(@as(u32, @intCast(removed)))),
                    @fromBackingInt(@intCast(@as(u32, @intCast(target)))),
                ));
            }
        }
    }
}

/// Classify every occurrence of every local in one reachable statement. The
/// switch is exhaustive so a new statement form fails to compile rather than
/// silently escaping classification.
fn classifyStatement(
    analysis: *Analysis,
    store: *const LirStore,
    operand_reads: *OperandReads,
    carrying_stmt: []OptionalU32,
    direct_call_position_by_arg: *collections.WriteFirstSlice(u8),
    current: LIR.CFStmtId,
) Error!void {
    const current_stmt = store.getCFStmtImmediate(current);
    body_clone.countStmtReads(store, operand_reads.holding, current_stmt.*);
    try operand_reads.noteLooks(analysis.gpa, store, analysis.layouts, analysis.solution, analysis.rc_local, current);
    switch (current_stmt.*) {
        .init_uninitialized => |stmt| {
            try analysis.useWhole(current, stmt.target);
        },
        .assign_ref => |stmt| {
            switch (stmt.op.kind) {
                .field => {
                    if (!try analysis.noteFieldRead(current, stmt.op.source, stmt.op.index, stmt.target)) {
                        try analysis.noteDef(stmt.target, current);
                    }
                },
                .local => {
                    carrying_stmt[@backingInt(stmt.op.source)] = .some(@backingInt(current));
                    if (stmt.target == stmt.op.source) {
                        try analysis.useWhole(current, stmt.op.source);
                    } else {
                        try analysis.noteAliasDef(current, stmt.target, stmt.op.source);
                    }
                },
                .discriminant => {
                    // The tag word is disjoint from every stored unit, so
                    // reading it is no use of a tag union. A view's tag word
                    // is in the representation its definition copied.
                    if (!analysis.isView(stmt.op.source)) {
                        if (analysis.solution.mergeSourcesOf(stmt.op.source).len != 0) {
                            try analysis.noteMention(current, stmt.op.source);
                        }
                        analysis.disqualify(stmt.op.source);
                    }
                    try analysis.noteDef(stmt.target, current);
                },
                .tag_payload, .tag_payload_struct => {
                    // A payload holding no refcounted data is read from the
                    // union's inline bytes, which outlive every take, so it
                    // observes none of the slots of a union root, or of a
                    // view, which has its own copy of them: the `Err`
                    // payload `?` reads on its error edge leaves the `Ok`
                    // record's fields free to leave the dying result.
                    if (!analysis.rc_local[@backingInt(stmt.target)] and
                        (analysis.unionRootOf(stmt.op.source) != null or analysis.unionViewOf(stmt.op.source) != null))
                    {
                        try analysis.noteDef(stmt.target, current);
                        return;
                    }
                    const target_index = @backingInt(stmt.target);
                    const representative_index = analysis.projected_container[target_index].get() orelse target_index;
                    if (representative_index != target_index) {
                        const representative: LIR.LocalId = @fromBackingInt(@intCast(representative_index));
                        try analysis.noteMention(current, stmt.op.source);
                        if (!analysis.solution.isBorrowed(stmt.target)) {
                            if (try analysis.entryOf(representative)) |candidate| {
                                try candidate.whole_uses.append(analysis.gpa, current);
                            }
                            if (analysis.unionViewOf(stmt.op.source)) |view| {
                                if (projectionOwnsAllRc(store, analysis.layouts, stmt.op.source, stmt.target, encodeProjection(stmt.op).?)) {
                                    const root = analysis.resolveRoot(stmt.op.source);
                                    if (try analysis.entryOf(root)) |root_candidate| {
                                        try root_candidate.equivalenced_reads.append(analysis.gpa, .{
                                            .read = .{ .stmt = current, .target = stmt.target, .slots = .{ .first = analysis.view_base[view], .count = 1 } },
                                            .representative = representative,
                                        });
                                    }
                                }
                            }
                        }
                    } else if (!try analysis.noteOwnedPayloadRead(current, stmt.target, stmt.op) and
                        !try analysis.noteWholePayloadRead(current, stmt.target, stmt.op))
                    {
                        const read: Analysis.PayloadRead = if (stmt.op.kind == .tag_payload_struct)
                            try analysis.notePayloadView(current, stmt.next, stmt.target, stmt.op)
                        else
                            .none;
                        if (read == .again) return;
                        if (read == .none) try analysis.useWhole(current, stmt.op.source);
                    }
                    try analysis.noteDef(stmt.target, current);
                },
                inline .list_reinterpret, .nominal => {
                    try analysis.useWhole(current, stmt.op.source);
                    analysis.disqualify(stmt.target);
                },
            }
        },
        .assign_literal => |stmt| {
            try analysis.noteDef(stmt.target, current);
        },
        .assign_call => |stmt| {
            const args = store.getLocalSpan(stmt.args);
            const sig = analysis.solution.sigOf(stmt.proc);
            for (0..GuardedList.borrowLen(args)) |i| {
                const arg = GuardedList.at(args, i);
                if (i < arc_sig.tracked_param_count and sig.paramMode(i) == .owned) {
                    carrying_stmt[@backingInt(arg)] = .some(@backingInt(current));
                    direct_call_position_by_arg.set(@backingInt(arg), @intCast(i));
                }
                try analysis.useWholeAt(arg, current);
            }
            try analysis.noteLentResult(stmt.target);
            try analysis.noteDef(stmt.target, current);
        },
        .assign_call_erased => |inline_stmt| {
            const stmt = store.stmtRow(inline_stmt.data);
            try analysis.useWhole(current, stmt.closure);
            if (stmt.reuse_source.get()) |reuse_source| try analysis.useWhole(current, reuse_source);
            const args = store.getLocalSpan(stmt.args);
            for (0..GuardedList.borrowLen(args)) |i| try analysis.useWholeAt(GuardedList.at(args, i), current);
            try analysis.noteDef(inline_stmt.target, current);
        },
        .assign_packed_erased_fn => |inline_stmt| {
            const stmt = store.stmtRow(inline_stmt.data);
            if (stmt.capture.get()) |capture| try analysis.useWhole(current, capture);
            if (stmt.reuse.get()) |reuse| try analysis.useWhole(current, reuse);
            try analysis.noteDef(inline_stmt.target, current);
        },
        .assign_low_level => |stmt| {
            const args = store.getLocalSpan(stmt.args);
            for (0..GuardedList.borrowLen(args)) |i| {
                const arg = GuardedList.at(args, i);
                try analysis.useWholeAt(arg, current);
            }
            try analysis.noteLentResult(stmt.target);
            try analysis.noteDef(stmt.target, current);
        },
        .assign_list => |stmt| {
            const elems = store.getLocalSpan(stmt.elems);
            for (0..GuardedList.borrowLen(elems)) |i| try analysis.useWholeAt(GuardedList.at(elems, i), current);
            try analysis.noteDef(stmt.target, current);
        },
        .assign_struct => |stmt| {
            const fields = store.getLocalSpan(stmt.fields);
            for (0..GuardedList.borrowLen(fields)) |i| try analysis.useWholeAt(GuardedList.at(fields, i), current);
            try analysis.noteLentResult(stmt.target);
            try analysis.noteDef(stmt.target, current);
        },
        .assign_tag => |stmt| {
            if (stmt.payload) |payload| try analysis.useWholeAt(payload, current);
            try analysis.noteLentResult(stmt.target);
            try analysis.noteDef(stmt.target, current);
        },
        .store_struct => |stmt| {
            try analysis.useWhole(current, stmt.dest);
            const fields = store.getLocalSpan(stmt.fields);
            for (0..GuardedList.borrowLen(fields)) |i| try analysis.useWhole(current, GuardedList.at(fields, i));
        },
        .store_tag => |stmt| {
            try analysis.useWhole(current, stmt.dest);
            if (stmt.payload) |payload| try analysis.useWhole(current, payload);
        },
        .set_local => |stmt| {
            try analysis.useWholeAt(stmt.value, current);
            if (stmt.mode == .initialize_join_param and analysis.explicit_init_join[@backingInt(stmt.target)]) {
                try analysis.noteDef(stmt.target, current);
            } else {
                try analysis.useWhole(current, stmt.target);
            }
        },
        .debug => |stmt| {
            try analysis.useWhole(current, stmt.message);
        },
        .expect => |stmt| {
            try analysis.useWhole(current, stmt.condition);
        },
        .expect_err => |stmt| try analysis.useWhole(current, stmt.message),
        .runtime_error, .comptime_exhaustiveness_failed, .jump => {},
        // The input contract is RC-free LIR; if RC statements ever appear
        // here, classifying their operands as whole uses stays sound.
        inline .incref, .decref, .free => |stmt| {
            try analysis.useWhole(current, stmt.value);
        },
        .decref_if_initialized => |stmt| {
            try analysis.useWhole(current, stmt.cond);
            try analysis.useWhole(current, stmt.value);
        },
        .switch_stmt => |stmt| {
            try analysis.useWhole(current, stmt.cond);
        },
        .switch_initialized_payload => |stmt| {
            try analysis.useWhole(current, stmt.cond);
            try analysis.useWhole(current, stmt.payload);
        },
        .str_match => |stmt_stmt| {
            const stmt = store.stmtRow(stmt_stmt.data);
            try analysis.useWhole(current, stmt_stmt.source);
            const steps = store.getStrMatchSteps(stmt.steps);
            for (0..GuardedList.borrowLen(steps)) |i| {
                switch (GuardedList.at(steps, i).capture) {
                    .discard => {},
                    .view => |view_local| try analysis.useWhole(current, view_local),
                }
            }
        },
        .str_match_set => |stmt| {
            try analysis.useWhole(current, stmt.source);
            const arms = store.getStrMatchArms(stmt.arms);
            for (0..GuardedList.borrowLen(arms)) |arm_index| {
                const arm = GuardedList.at(arms, arm_index);
                const steps = store.getStrMatchSteps(arm.steps);
                for (0..GuardedList.borrowLen(steps)) |i| {
                    switch (GuardedList.at(steps, i).capture) {
                        .discard => {},
                        .view => |view_local| try analysis.useWhole(current, view_local),
                    }
                }
            }
        },
        // Join parameters are excluded by the gate; the condition locals
        // are scalar presence words.
        .join => {},
        .ret => |stmt| try analysis.useWholeAt(stmt.value, current),
        .crash => |stmt| if (stmt.msg.localId()) |message| try analysis.useWholeAt(message, current),
        // Dynamic operations observe/consume whole operand values. Record
        // those program points, so a later field take can end their lifetime.
        .dyn => |stmt| {
            const Use = struct {
                analysis: *Analysis,
                current: LIR.CFStmtId,

                fn visit(self: *const @This(), operand: LIR.LocalId) Error!void {
                    try self.analysis.useWholeAt(operand, self.current);
                }
            };
            const use: Use = .{ .analysis = analysis, .current = current };
            try DynOps.Operands.of(store.stmtRow(stmt.data)).each(store, &use, Use.visit);
            if (stmt.target) |target| {
                try analysis.noteLentResult(target);
                try analysis.noteDef(target, current);
            }
        },
    }
}

/// A consuming operand, its position, and the statement after it.
const OperandUse = struct {
    operand: LIR.LocalId,
    position: u8,
    next: LIR.CFStmtId,
};

/// The payloads that can hold the unit of the value they are all of while join
/// parameters and several-lender call results borrow from them.
///
/// Where that value is owned, taking it apart moves its unit into such a
/// payload, and what borrows from the payload then lives by the payload's unit
/// instead (`Solution.adoptHeldBindings`). A join parameter borrows across the
/// join's jumps, so the payload must be read before the join: a read inside it
/// reads another value each time around.
const LendingPayloads = struct {
    facts: Facts,
    /// The joins that declare each merged borrow, chained by parameter.
    joins: std.ArrayList(DeclaringJoin) = .empty,
    first_join: std.AutoHashMapUnmanaged(u32, u32) = .empty,
    reached: std.AutoHashMapUnmanaged(u32, void) = .empty,
    work: std.ArrayList(u32) = .empty,

    const DeclaringJoin = struct { stmt: LIR.CFStmtId, next: OptionalU32 };

    const Facts = struct {
        solution: *const arc_solve.Solution,
        is_param: []const bool,
        projected_root: []const OptionalU32,
        projected_stmt: []const OptionalU32,
        /// The solved borrows, each chained to the local it reads through.
        child_heads: []const OptionalU32,
        child_edges: []const BorrowChildEdge,
    };

    fn init(gpa: Allocator, store: *const LirStore, ranges: []const StatementFacts, facts: Facts) Allocator.Error!LendingPayloads {
        var self = LendingPayloads{ .facts = facts };
        errdefer self.deinit(gpa);
        for (ranges) |range| for (range.merging_joins.items) |stmt| {
            const params = store.getLocalSpan(store.getCFStmtImmediate(stmt).join.params);
            for (0..GuardedList.borrowLen(params)) |position| {
                const param = GuardedList.at(params, position);
                if (facts.solution.mergeSourcesOf(param).len == 0) continue;
                const first = try self.first_join.getOrPut(gpa, @backingInt(param));
                const next: OptionalU32 = if (first.found_existing) .some(first.value_ptr.*) else .none;
                first.value_ptr.* = @intCast(self.joins.items.len);
                try self.joins.append(gpa, .{ .stmt = stmt, .next = next });
            }
        };
        return self;
    }

    fn deinit(self: *LendingPayloads, gpa: Allocator) void {
        self.joins.deinit(gpa);
        self.first_join.deinit(gpa);
        self.reached.deinit(gpa);
        self.work.deinit(gpa);
    }

    /// Whether `payload` is such a payload.
    fn lends(self: *LendingPayloads, gpa: Allocator, dominance: *ComponentDominance, payload: LIR.LocalId) Error!bool {
        const facts = self.facts;
        const root = facts.projected_root[@backingInt(payload)].get() orelse return false;
        // A borrowed root has a unit to move only where it is a parameter that
        // some emission owns.
        const root_local: LIR.LocalId = @fromBackingInt(root);
        if (facts.solution.isBorrowed(root_local) and (!facts.is_param[root] or facts.solution.isJoinParam(root_local))) return false;
        const read: LIR.CFStmtId = @fromBackingInt(facts.projected_stmt[@backingInt(payload)].get() orelse return false);
        self.reached.clearRetainingCapacity();
        self.work.clearRetainingCapacity();
        try self.work.append(gpa, @backingInt(payload));
        while (self.work.pop()) |lender| {
            var cursor = facts.child_heads[lender];
            while (cursor.get()) |edge_index| {
                const edge = facts.child_edges[edge_index];
                cursor = edge.next;
                if ((try self.reached.getOrPut(gpa, edge.local)).found_existing) continue;
                var join = if (self.first_join.get(edge.local)) |first| OptionalU32.some(first) else .none;
                while (join.get()) |join_index| {
                    const declaring = self.joins.items[join_index];
                    if (!try dominance.dominates(gpa, read, declaring.stmt)) return false;
                    join = declaring.next;
                }
                try self.work.append(gpa, edge.local);
            }
        }
        return true;
    }
};

/// Whether a binding on the value path from the borrowed read binding `root`
/// down to `local` (`root` and `local` included) holds a unit of its own: a
/// take binding, or an owned-only one in the emissions its take applies to.
/// Such a binding holds the unit that the take of a projected container
/// solved earlier moved into it, so consuming `local` consumes that binding's
/// unit, never the field `root` reads.
fn valuePathHoldsUnit(analysis: *const Analysis, solution: *const arc_solve.Solution, result: *const Dismantles, local: LIR.LocalId, root: u32) bool {
    var cursor = @backingInt(solution.unitLocalOf(local));
    var steps: usize = 0;
    while (true) {
        if (result.take_bindings[cursor] or result.owned_only_binding_roots.items[cursor] != .none) return true;
        if (cursor == root) return false;
        const source = projectionLender(analysis, cursor) orelse dismantleInvariant("ARC dismantle operand left its read's projection chain");
        cursor = @backingInt(solution.unitLocalOf(@fromBackingInt(source)));
        steps += 1;
        if (steps > analysis.projection_source.len) dismantleInvariant("ARC dismantle projection chain contained a cycle");
    }
}

/// Whether `local` carries the value of the borrowed read binding `root`:
/// it is the binding or a borrowed pure same-value alias of it, or an
/// ownership-complete projection (through any number of such projections
/// and aliases) of one. A complete projection holds every refcounted byte
/// its source owns, so consuming it consumes the source's whole unit.
///
/// A payload in a recursion box's slot (`BoxedPayloads`) ends the chain unless
/// `chain` passes through such slots.
fn carriesReadValue(analysis: *const Analysis, solution: *const arc_solve.Solution, local: LIR.LocalId, root: u32, chain: ValueChain) bool {
    var cursor = @backingInt(solution.unitLocalOf(local));
    var steps: usize = 0;
    var crossed_box = false;
    while (cursor != root) {
        const source = projectionLender(analysis, cursor) orelse switch (chain) {
            .unboxed => return false,
            .through_boxes, .past_a_box => boxed: {
                crossed_box = true;
                break :boxed analysis.boxed_payloads.get(cursor) orelse return false;
            },
        };
        cursor = @backingInt(solution.unitLocalOf(@fromBackingInt(source)));
        steps += 1;
        if (steps > analysis.projection_source.len) dismantleInvariant("ARC dismantle projection chain contained a cycle");
    }
    return switch (chain) {
        .unboxed, .through_boxes => true,
        .past_a_box => crossed_box,
    };
}

/// Which ownership-complete projections a value chain follows
/// (`carriesReadValue`).
const ValueChain = enum {
    /// Only projections whose consumption moves the unit of the value they
    /// read.
    unboxed,
    /// Also borrowed payloads in slots that can be recursion boxes. Their
    /// consumption moves the unit once each such read is a take.
    through_boxes,
    /// As `through_boxes`, for a chain that passes at least one such payload.
    past_a_box,
};

/// Each borrowed read of a dynamic tag union's only payload from a slot that
/// can be a recursion box (`LIR.RefExtra.payload_boxable`). The payload holds
/// every refcounted byte of the union, but only a take at the read releases
/// the box, so the read starts an ownership place of its own: it holds the
/// union's unit from the read on where something consumes that unit
/// through it, and is an ordinary borrow everywhere else. Maps the payload
/// local to the union local it is read from.
const BoxedPayloads = std.AutoHashMapUnmanaged(u32, u32);

fn readsPayloadInBox(store: *const LirStore, solution: *const arc_solve.Solution, stmt: LIR.CFStmtId) bool {
    const assign = store.getCFStmtImmediate(stmt).assign_ref;
    return assign.op.kind == .tag_payload_struct and solution.isBorrowed(assign.target) and
        store.stmtRowOrDefault(assign.extra).payload_boxable;
}

/// The boxed payload that `payload`'s value is read through, if any.
fn enclosingBoxedPayload(analysis: *const Analysis, solution: *const arc_solve.Solution, payload: u32) ?u32 {
    var source = analysis.boxed_payloads.get(payload).?;
    while (true) {
        const cursor = @backingInt(solution.unitLocalOf(@fromBackingInt(source)));
        if (analysis.boxed_payloads.contains(cursor)) return cursor;
        source = projectionLender(analysis, cursor) orelse return null;
    }
}

/// Adds `payload`, and every boxed payload its value is read through, to
/// `held`: a payload can hold a unit only where the one enclosing it does, so
/// none is added when one of them can hold no unit (`no_hold`).
fn holdBoxedPayload(gpa: Allocator, analysis: *const Analysis, solution: *const arc_solve.Solution, no_hold: []const bool, held: *std.AutoHashMapUnmanaged(u32, void), payload: u32) Allocator.Error!void {
    var checked: ?u32 = payload;
    while (checked) |cursor| : (checked = enclosingBoxedPayload(analysis, solution, cursor)) {
        if (held.contains(cursor)) break;
        if (no_hold[cursor]) return;
    }
    var added: ?u32 = payload;
    while (added) |cursor| : (added = enclosingBoxedPayload(analysis, solution, cursor)) {
        if ((try held.getOrPut(gpa, cursor)).found_existing) return;
    }
}

/// `mask`, a mask of the pieces of one variant of a tag union, among the
/// union's own, where the variant's start at `first_piece`.
fn shiftedPieces(mask: u64, first_piece: u32) u64 {
    return if (mask == 0) 0 else mask << @intCast(first_piece);
}

/// The parameter position a local is bound by.
const ParamInfo = struct { proc: u32, position: u16, ambiguous: bool = false };

/// One committed fact of a component to retract when it solves again.
const UndoEntry = union(enum) {
    take: LIR.CFStmtId,
    owned_only_take: LIR.CFStmtId,
    complete_take: LIR.CFStmtId,
    take_binding: LIR.LocalId,
    binding_root: LIR.LocalId,
    restitution: CallArg,
    operand_take: CallArg,
    owned_only_operand_take: CallArg,
    move_site: CallArg,
    field_death: FieldDeathPoint,
    container: LIR.LocalId,
    owned_only_container: LIR.LocalId,
    /// A tag union that dismantles through one more variant than `prior`.
    union_container: struct { union_local: LIR.LocalId, owned_only: bool, prior: ?Container },
    path_take: LIR.LocalId,
    reread_alias: u32,
    benefit_slots: struct { key: u32, previous: ?[]const SlotRange },
};

/// Holds the boxed payload that `stmt` reads, if any, where a consuming
/// operand or an owned return receives its union's unit through it.
fn holdConsumedPayload(
    gpa: Allocator,
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    analysis: *const Analysis,
    owner: LIR.LirProcSpecId,
    param_benefits: []const arc_sig.ParamMask,
    rc_local: []const bool,
    no_hold: []const bool,
    borrow_child_heads: []const OptionalU32,
    borrow_child_edges: []const BorrowChildEdge,
    borrow_stack: *std.ArrayList(u32),
    forest: *std.ArrayList(u32),
    forest_mark: []bool,
    stmt: LIR.CFStmtId,
    held: *std.AutoHashMapUnmanaged(u32, void),
) Error!void {
    const payload = @backingInt(store.getCFStmtImmediate(stmt).assign_ref.target);
    if (!analysis.boxed_payloads.contains(payload) or held.contains(payload)) return;
    try collectBorrowForest(gpa, store, analysis, borrow_child_heads, borrow_child_edges, borrow_stack, forest, forest_mark, payload);
    defer for (forest.items) |borrower| {
        forest_mark[borrower] = false;
    };
    const consumed = forestHasOperandSite(store, solution, owner, analysis, param_benefits, rc_local, forest.items, forest_mark, payload, .through_boxes, null) or
        (solution.sigOf(owner).ret_mode == .borrowed and forestReturns(store, solution, analysis, forest.items, forest_mark, payload));
    if (consumed) try holdBoxedPayload(gpa, analysis, solution, no_hold, held, payload);
}

/// Holds every boxed payload that a container of `candidates` read out of it
/// dismantles through.
fn holdDismantledPayloads(
    gpa: Allocator,
    solution: *const arc_solve.Solution,
    analysis: *const Analysis,
    result: *const Dismantles,
    candidates: []const u32,
    no_hold: []const bool,
    held: *std.AutoHashMapUnmanaged(u32, void),
) Error!void {
    for (candidates) |candidate_index| {
        if (!result.owned_only_containers.contains(@fromBackingInt(candidate_index))) continue;
        const root_index = result.owned_only_binding_roots.items[candidate_index].get() orelse continue;
        if (!analysis.boxed_payloads.contains(root_index)) continue;
        try holdBoxedPayload(gpa, analysis, solution, no_hold, held, root_index);
    }
}

/// Commits `read` as the take that moves the unit of `holder` into the held
/// boxed payload `payload`, in every emission where `holder` holds one.
fn takeHeldPayload(
    gpa: Allocator,
    solution: *const arc_solve.Solution,
    result: *Dismantles,
    undo: *std.ArrayList(UndoEntry),
    holder: u32,
    payload: LIR.LocalId,
    read: LIR.CFStmtId,
) Error!void {
    const payload_index = @backingInt(payload);
    if (!solution.isBorrowed(@fromBackingInt(holder)) or result.take_bindings[holder]) {
        if (!result.take_bindings[payload_index]) {
            result.take_bindings[payload_index] = true;
            try undo.append(gpa, .{ .take_binding = payload });
        }
    } else if (result.owned_only_binding_roots.items[payload_index] == .none) {
        result.owned_only_binding_roots.items[payload_index] = .some(holder);
        try undo.append(gpa, .{ .binding_root = payload });
    }
    if (result.complete_takes.get(read) == null) {
        try result.complete_takes.put(read, @fromBackingInt(holder));
        try undo.append(gpa, .{ .complete_take = read });
    }
}

/// Publishes the parameter benefit of each container of `candidates` read out
/// of a held boxed payload: it activates from the parameter whose unit
/// reaches that payload.
fn publishHeldPayloadBenefits(
    solution: *const arc_solve.Solution,
    result: *Dismantles,
    candidates: []const u32,
    held: *const std.AutoHashMapUnmanaged(u32, void),
    param_info: *const std.AutoHashMapUnmanaged(u32, ParamInfo),
    component_of_proc: []const u32,
    component: usize,
) void {
    for (candidates) |candidate_index| {
        if (!result.owned_only_containers.contains(@fromBackingInt(candidate_index))) continue;
        var root_index = result.owned_only_binding_roots.items[candidate_index].get() orelse continue;
        if (!held.contains(root_index)) continue;
        while (result.owned_only_binding_roots.items[root_index].get()) |next_root| root_index = next_root;
        const source_info = param_info.get(root_index) orelse continue;
        if (source_info.ambiguous) continue;
        if (solution.isPinnedProc(@fromBackingInt(source_info.proc))) continue;
        if (component_of_proc[source_info.proc] != component) {
            dismantleInvariant("ARC dismantle parameter benefit left its call-graph component");
        }
        result.owned_only_param_benefits[source_info.proc] |= arc_sig.paramBit(source_info.position).?;
    }
}

fn projectionLender(analysis: *const Analysis, cursor: u32) ?u32 {
    if (analysis.materialized_lenders.count() != 0) {
        if (analysis.materialized_lenders.get(cursor)) |lender| return lender;
    }
    return analysis.projection_source[cursor].get();
}

/// Where `stmt` consumes exactly one member of a borrowed read's forest, and
/// that member carries the read's value: it is the read's binding `root`, a
/// borrowed pure same-value alias of it, or an ownership-complete projection
/// of either (see `carriesReadValue`), at an owned direct-call position, a
/// borrowed one whose owned variant takes a field, a consumed low-level
/// position, or a retained one whose result can hold the operand. A member
/// borrowed onward from the binding through a partial field or payload read,
/// a borrowed low-level result, or a lent call result holds a different
/// value, so consuming it only observes the field, as does any other mention
/// or a second mention in the same statement.
fn operandSiteUse(
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    analysis: *const Analysis,
    owner: LIR.LirProcSpecId,
    param_benefits: []const arc_sig.ParamMask,
    rc_local: []const bool,
    forest_mark: []const bool,
    root: u32,
    stmt_id: LIR.CFStmtId,
    chain: ValueChain,
) ?OperandUse {
    switch (store.getCFStmtImmediate(stmt_id).*) {
        .assign_call => |stmt| {
            if (forest_mark[@backingInt(stmt.target)]) return null;
            const args = store.getLocalSpan(stmt.args);
            const sig = solution.sigOf(stmt.proc);
            var found: ?OperandUse = null;
            for (0..GuardedList.borrowLen(args)) |position| {
                const arg = GuardedList.at(args, position);
                if (!forest_mark[@backingInt(arg)]) continue;
                if (found != null or position >= arc_sig.tracked_param_count or !rc_local[@backingInt(arg)]) return null;
                if (!carriesReadValue(analysis, solution, arg, root, chain)) return null;
                const bit = arc_sig.paramBit(position).?;
                // A borrowed position takes a field only through the
                // callee's owned variant, which only a call within the
                // callee's emission unit may demand. A call writing a
                // borrowed join parameter through a return that borrows this
                // position keeps the position borrowed: the parameter holds
                // no unit on any path into its join.
                const keeps_borrowed_return = sig.ret_mode == .borrowed and (sig.ret_lenders & bit) != 0 and
                    solution.isJoinParam(stmt.target) and solution.isBorrowed(stmt.target);
                const consumes = switch (sig.paramMode(position)) {
                    .owned => true,
                    .borrowed => !keeps_borrowed_return and !solution.isPinnedProc(stmt.proc) and arc_solve.sharesEmissionUnit(store, owner, stmt.proc) and (param_benefits[@backingInt(stmt.proc)] & bit) != 0,
                };
                if (!consumes) return null;
                found = .{ .operand = arg, .position = @intCast(position), .next = stmt.next };
            }
            return found;
        },
        .assign_low_level => |stmt| {
            if (forest_mark[@backingInt(stmt.target)]) return null;
            const args = store.getLocalSpan(stmt.args);
            const effect = store.stmtRow(stmt.rc_effect);
            const mask = effect.consume_args | effect.retain_args;
            var found: ?OperandUse = null;
            for (0..GuardedList.borrowLen(args)) |position| {
                const arg = GuardedList.at(args, position);
                if (!forest_mark[@backingInt(arg)]) continue;
                if (found != null or position >= 64 or !rc_local[@backingInt(arg)]) return null;
                if (!carriesReadValue(analysis, solution, arg, root, chain)) return null;
                const bit = @as(u64, 1) << @intCast(position);
                if ((mask & bit) == 0) return null;
                // A retained operand moves into the result only when the
                // result can hold it.
                if ((effect.consume_args & bit) == 0 and !rc_local[@backingInt(stmt.target)]) return null;
                found = .{ .operand = arg, .position = @intCast(position), .next = stmt.next };
            }
            return found;
        },
        .init_uninitialized,
        .assign_ref,
        .assign_literal,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .assign_list,
        .dyn,
        .assign_struct,
        .assign_tag,
        .store_struct,
        .store_tag,
        .set_local,
        .debug,
        .expect,
        .expect_err,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .switch_stmt,
        .switch_initialized_payload,
        .str_match,
        .str_match_set,
        .join,
        .jump,
        .ret,
        .crash,
        => return null,
    }
}

/// Scratch storage of `forwardsWholeOnEveryReturn`, reused across queries.
const ForwardScratch = struct {
    forwards: std.ArrayList(u32),
    visited: std.bit_set.DynamicBitSetUnmanaged,
    stack: std.ArrayList(LIR.CFStmtId),
    successors: std.ArrayList(LIR.CFStmtId),
    /// The join index of procedure `joins_proc`, shared by the queries for
    /// that procedure's parameters; absent before the first query.
    joins: JoinBodies,
    joins_proc: OptionalU32,
    /// The statements one place-use walk has visited, and one statement's
    /// place uses.
    place_seen: std.AutoHashMapUnmanaged(u32, void) = .empty,
    place_uses: std.ArrayList(LIR.LocalId) = .empty,
    /// One place-use query's resolved place leaders and overridden tail
    /// carriers.
    place_leaders: std.AutoHashMapUnmanaged(u32, u32) = .empty,
    place_carriers: std.ArrayList(LIR.LocalId) = .empty,

    fn deinit(self: *ForwardScratch, gpa: Allocator) void {
        self.place_seen.deinit(gpa);
        self.place_uses.deinit(gpa);
        self.place_leaders.deinit(gpa);
        self.place_carriers.deinit(gpa);
        self.forwards.deinit(gpa);
        self.visited.deinit(gpa);
        self.stack.deinit(gpa);
        self.successors.deinit(gpa);
        self.joins.deinit(gpa);
    }
};

/// Whether `proc` forwards the whole unit of its borrowed parameter `param`
/// on every returning path and does nothing else with it. Every mention of
/// the parameter's borrow forest must define another member of the forest
/// (a pure alias or an ownership-complete projection), read a discriminant,
/// or consume a member carrying the parameter's whole unit
/// (`carriesReadValue`): at a callee position its signature owns or takes
/// totally, at a consumed low-level position, into an aggregate, or as an
/// owned return. Every path from the procedure's body to a return must then
/// pass such a consuming mention. The borrowed base retains the parameter's
/// unit at each of those mentions, so an owned base, which moves it at the
/// last one, costs no caller more and spares the dying argument's release.
fn forwardsWholeOnEveryReturn(
    gpa: Allocator,
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    analysis: *const Analysis,
    component_totals: []const arc_sig.ParamMask,
    borrow_child_heads: []const OptionalU32,
    borrow_child_edges: []const BorrowChildEdge,
    borrow_stack: *std.ArrayList(u32),
    forest: *std.ArrayList(u32),
    forest_mark: []bool,
    scratch: *ForwardScratch,
    proc: LIR.LirProcSpecId,
    sig: arc_sig.RcSig,
    param: LIR.LocalId,
) Error!bool {
    const root = @backingInt(param);
    try collectBorrowForest(gpa, store, analysis, borrow_child_heads, borrow_child_edges, borrow_stack, forest, forest_mark, root);
    defer for (forest.items) |member| {
        forest_mark[member] = false;
    };
    scratch.forwards.clearRetainingCapacity();
    for (forest.items) |member| {
        for (analysis.mentions.group(member)) |mention| {
            const stmt_id: LIR.CFStmtId = @fromBackingInt(mention);
            switch (store.getCFStmtImmediate(stmt_id).*) {
                .assign_ref => |stmt| {
                    if (stmt.op.kind == .discriminant) continue;
                    const defines_member = forest_mark[@backingInt(stmt.target)] and switch (stmt.op.kind) {
                        .local => true,
                        .field, .tag_payload, .tag_payload_struct => analysis.projection_source[@backingInt(stmt.target)] != .none,
                        .discriminant, .list_reinterpret, .nominal => false,
                    };
                    if (!defines_member) return false;
                },
                .assign_call => |stmt| {
                    const args = store.getLocalSpan(stmt.args);
                    const callee_sig = solution.sigOf(stmt.proc);
                    var found = false;
                    for (0..GuardedList.borrowLen(args)) |position| {
                        const arg = GuardedList.at(args, position);
                        if (!forest_mark[@backingInt(arg)]) continue;
                        if (found or position >= arc_sig.tracked_param_count) return false;
                        if (!carriesReadValue(analysis, solution, arg, root, .unboxed)) return false;
                        const bit = arc_sig.paramBit(position).?;
                        const total = (component_totals[@backingInt(stmt.proc)] & bit) != 0;
                        if (callee_sig.paramMode(position) != .owned and !total) return false;
                        found = true;
                    }
                    if (!found) return false;
                    try scratch.forwards.append(gpa, mention);
                },
                .assign_low_level => |stmt| {
                    const args = store.getLocalSpan(stmt.args);
                    const effect = store.stmtRow(stmt.rc_effect);
                    var found = false;
                    for (0..GuardedList.borrowLen(args)) |position| {
                        const arg = GuardedList.at(args, position);
                        if (!forest_mark[@backingInt(arg)]) continue;
                        if (found or position >= 64) return false;
                        if (!carriesReadValue(analysis, solution, arg, root, .unboxed)) return false;
                        if ((effect.consume_args & (@as(u64, 1) << @intCast(position))) == 0) return false;
                        found = true;
                    }
                    if (!found) return false;
                    try scratch.forwards.append(gpa, mention);
                },
                .assign_struct => |stmt| {
                    if (!aggregateMovesWhole(solution, analysis, forest_mark, root, store.getLocalSpan(stmt.fields))) return false;
                    try scratch.forwards.append(gpa, mention);
                },
                .assign_list => |stmt| {
                    if (!aggregateMovesWhole(solution, analysis, forest_mark, root, store.getLocalSpan(stmt.elems))) return false;
                    try scratch.forwards.append(gpa, mention);
                },
                .assign_tag => |stmt| {
                    const payload = stmt.payload orelse return false;
                    if (!forest_mark[@backingInt(payload)] or !carriesReadValue(analysis, solution, payload, root, .unboxed)) return false;
                    try scratch.forwards.append(gpa, mention);
                },
                .ret => |stmt| {
                    if (sig.ret_mode != .owned) return false;
                    if (!forest_mark[@backingInt(stmt.value)] or !carriesReadValue(analysis, solution, stmt.value, root, .unboxed)) return false;
                    try scratch.forwards.append(gpa, mention);
                },
                .init_uninitialized,
                .assign_literal,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .store_struct,
                .store_tag,
                .set_local,
                .debug,
                .expect,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .crash,
                .dyn,
                => return false,
            }
        }
    }
    if (scratch.forwards.items.len == 0) return false;

    // Every path from the body to a return passes a forward: no return is
    // reachable from the body without entering one.
    if (scratch.joins_proc != OptionalU32.some(@backingInt(proc))) {
        scratch.joins.clear();
        try scratch.joins.collect(gpa, store, solution.procStatements(proc));
        scratch.joins_proc = .some(@backingInt(proc));
    }
    scratch.visited.unsetAll();
    for (scratch.forwards.items) |forward| scratch.visited.set(forward);
    scratch.stack.clearRetainingCapacity();
    const body = store.getProcSpecImmediate(proc).arcBody() orelse return false;
    if (scratch.visited.isSet(@backingInt(body))) return true;
    scratch.visited.set(@backingInt(body));
    try scratch.stack.append(gpa, body);
    while (scratch.stack.pop()) |cursor| {
        if (store.getCFStmtImmediate(cursor).* == .ret) return false;
        scratch.successors.clearRetainingCapacity();
        try appendControlFlowSuccessors(store, &scratch.successors, cursor, &scratch.joins, gpa);
        for (scratch.successors.items) |next| {
            const index = @backingInt(next);
            if (scratch.visited.isSet(index)) continue;
            scratch.visited.set(index);
            try scratch.stack.append(gpa, next);
        }
    }
    return true;
}

/// What one statement does to ownership places, as the place-use query
/// sees it: the place root it rebinds, and whether it uses every place. The
/// locals whose places it uses are appended to the query's list.
pub const StmtPlaceFacts = struct {
    rebinds: ?LIR.LocalId = null,
    uses_every_place: bool = false,
};

/// The locals whose ownership places `stmt_id` uses, for an emission
/// described by `ctx`: `placeBindingBorrowed(local)` says whether the
/// emission binds a local borrowed, `placeReadUsesUnit(target)` whether a
/// projection into `target` uses the stored unit it reads, and
/// `appendRestitutionBoundaryUses(stmt, uses)` names the parameters a
/// restitution boundary hands back. Borrowed pure aliases, discriminant
/// reads, non-RC field reads, and representation-only field reads only touch
/// the inline representation and do not use the stored unit; whole-value
/// operands and RC-bearing projections of any place member do. An owned pure alias of a member
/// retains through the place at its bind, so that bind is a use even though
/// the alias itself then carries its own unit. String matches use only their
/// operands: a borrowed capture view reaches `source`'s place through its
/// borrow link, and an owned capture retains through `source` at the match.
/// ARC's ownership-place query and dismantle's last-use test for parameter
/// benefits share this one definition.
pub fn stmtPlaceUses(
    store: *const LirStore,
    stmt_id: LIR.CFStmtId,
    ctx: anytype,
    gpa: Allocator,
    uses: *std.ArrayList(LIR.LocalId),
) Allocator.Error!StmtPlaceFacts {
    const node = store.getCFStmt(stmt_id);
    switch (node) {
        .assign_ref => |assign| switch (assign.op.kind) {
            .local => if (assign.op.source != assign.target and !ctx.placeBindingBorrowed(assign.target)) try uses.append(gpa, assign.op.source),
            .discriminant => {},
            inline .field, .tag_payload, .tag_payload_struct => if (ctx.placeReadUsesUnit(assign.target)) try uses.append(gpa, assign.op.source),
            inline .list_reinterpret, .nominal => if (!ctx.placeBindingBorrowed(assign.target)) try uses.append(gpa, assign.op.source),
        },
        inline .assign_call, .assign_low_level => |assign| try appendSpanLocals(store, gpa, uses, assign.args),
        .assign_call_erased => |assign_stmt| {
            const assign = store.stmtRow(assign_stmt.data);
            try uses.append(gpa, assign.closure);
            if (assign.reuse_source.get()) |reuse_source| try uses.append(gpa, reuse_source);
            try appendSpanLocals(store, gpa, uses, assign.args);
        },
        .assign_packed_erased_fn => |assign_stmt| {
            const assign = store.stmtRow(assign_stmt.data);
            if (assign.capture.get()) |capture| try uses.append(gpa, capture);
            if (assign.reuse.get()) |reuse| try uses.append(gpa, reuse);
        },
        .assign_tag => |assign| if (assign.payload) |payload| try uses.append(gpa, payload),
        .assign_list => |assign| try appendSpanLocals(store, gpa, uses, assign.elems),
        .assign_struct => |assign| try appendSpanLocals(store, gpa, uses, assign.fields),
        .store_struct => |assign| {
            try uses.append(gpa, assign.dest);
            try appendSpanLocals(store, gpa, uses, assign.fields);
        },
        .store_tag => |assign| {
            try uses.append(gpa, assign.dest);
            if (assign.payload) |payload| try uses.append(gpa, payload);
        },
        // Rebinding the place ends this definition. Uses reached through
        // the following jump belong to the newly written join value, not
        // to the value whose projection is being considered here. Every
        // statement that writes the place ends it the same way, which is
        // what stops a walk when it follows a loop edge back to the
        // definition.
        .set_local => |assign| try uses.append(gpa, assign.value),
        .debug => |debug_stmt| try uses.append(gpa, debug_stmt.message),
        .expect => |expect_stmt| try uses.append(gpa, expect_stmt.condition),
        .incref => |rc| try uses.append(gpa, rc.value),
        .switch_stmt => |switch_stmt| try uses.append(gpa, switch_stmt.cond),
        .switch_initialized_payload => |switch_stmt| {
            try uses.append(gpa, switch_stmt.cond);
            try uses.append(gpa, switch_stmt.payload);
        },
        .ret => |ret_stmt| {
            try uses.append(gpa, ret_stmt.value);
            try ctx.appendRestitutionBoundaryUses(stmt_id, uses);
        },
        .crash => |crash_stmt| if (crash_stmt.msg.localId()) |message| try uses.append(gpa, message),
        .expect_err => |expect_err_stmt| try uses.append(gpa, expect_err_stmt.message),
        .decref, .decref_if_initialized, .free => return .{ .uses_every_place = true },
        inline .str_match, .str_match_set => |match| try uses.append(gpa, match.source),
        // Every operand of an opaque dynamic operation uses its place.
        .dyn => |dyn_stmt| try DynOps.Operands.of(store.stmtRow(dyn_stmt.data)).appendAll(store, gpa, uses),
        .jump => try ctx.appendRestitutionBoundaryUses(stmt_id, uses),
        .assign_literal,
        .init_uninitialized,
        .join,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        => {},
    }
    return .{ .rebinds = body_clone.definedTarget(node) };
}

fn appendSpanLocals(store: *const LirStore, gpa: Allocator, uses: *std.ArrayList(LIR.LocalId), span: LIR.LocalSpan) Allocator.Error!void {
    const locals = store.getLocalSpan(span);
    for (0..GuardedList.borrowLen(locals)) |index| try uses.append(gpa, GuardedList.at(locals, index));
}

/// Appends the parameters of `proc`, and the records holding units of them,
/// that the restitution boundary `stmt` hands back, whole or in part.
pub fn appendRestitutionParams(
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    proc: LIR.LirProcSpecId,
    stmt: LIR.CFStmtId,
    gpa: Allocator,
    uses: *std.ArrayList(LIR.LocalId),
) Allocator.Error!void {
    try uses.appendSlice(gpa, solution.restitutionPlacesAt(stmt));
    const mask = solution.restitutionParamsAt(stmt);
    if (mask == 0) return;
    const params = store.getLocalSpan(store.getProcSpecImmediate(proc).args);
    for (0..GuardedList.borrowLen(params)) |position| {
        const bit = arc_sig.paramBit(position) orelse break;
        if ((mask & bit) == 0) continue;
        try uses.append(gpa, GuardedList.at(params, position));
    }
}

/// The emission of a procedure that owns its parameter `root`, as
/// `stmtPlaceUses` and ARC's ownership plan see it before ARC runs: the
/// base signature with `root`'s position owned, and the bindings that
/// emission overrides to owned (`installOwnedBindingOverrides`).
const ParamEmissionPlaces = struct {
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    result: *const Dismantles,
    rc_local: []const bool,
    proc: LIR.LirProcSpecId,
    root: LIR.LocalId,
    sig: arc_sig.RcSig,
    /// The locals that hold a unit of their own because a recursive tail call
    /// moves it: those of the arguments that do not outlive the component
    /// under `sig` and are no complete projection, which moves its root's
    /// unit instead.
    carriers: []const LIR.LocalId,
    gpa: Allocator,

    pub fn placeBindingBorrowed(self: *const ParamEmissionPlaces, local: LIR.LocalId) bool {
        return self.solution.isBorrowed(local) and !self.overridden(local);
    }

    pub fn placeReadUsesUnit(self: *const ParamEmissionPlaces, target: LIR.LocalId) bool {
        return self.rc_local[@backingInt(target)] and !self.solution.isRepresentationField(target);
    }

    pub fn appendRestitutionBoundaryUses(self: *const ParamEmissionPlaces, stmt: LIR.CFStmtId, uses: *std.ArrayList(LIR.LocalId)) Allocator.Error!void {
        if (self.sig.outcomes.isEmpty()) return;
        try appendRestitutionParams(self.store, self.solution, self.proc, stmt, self.gpa, uses);
    }

    /// Whether the emission binds `local` owned with a unit of its own
    /// although the solve may have bound it borrowed: a parameter solved
    /// borrowed at a position the emission owns, a take binding, a
    /// recursive tail carrier whose argument does not outlive the
    /// component, and an owned-only take binding whose root is one of these.
    fn overridden(self: *const ParamEmissionPlaces, local: LIR.LocalId) bool {
        var cursor = local;
        var steps: usize = 0;
        while (true) {
            if (self.overriddenDirectly(cursor)) return true;
            if (!self.rc_local[@backingInt(cursor)]) return false;
            const root = self.result.owned_only_binding_roots.items[@backingInt(cursor)].get() orelse return false;
            cursor = @fromBackingInt(root);
            steps += 1;
            if (steps > self.store.localCount()) dismantleInvariant("ARC dismantle owned-only binding roots contained a cycle");
        }
    }

    fn overriddenDirectly(self: *const ParamEmissionPlaces, local: LIR.LocalId) bool {
        if (self.solution.isBorrowed(local)) {
            const params = self.store.getLocalSpan(self.store.getProcSpecImmediate(self.proc).args);
            for (0..@min(GuardedList.borrowLen(params), arc_sig.tracked_param_count)) |position| {
                if (GuardedList.at(params, position) == local and self.sig.paramMode(position) == .owned) return true;
            }
        }
        if (self.rc_local[@backingInt(local)] and self.result.take_bindings[@backingInt(local)]) return true;
        return std.mem.findScalar(LIR.LocalId, self.carriers, local) != null;
    }

    /// The leader of `local`'s ownership place in the emission, by the rule
    /// ARC's ownership plan follows: a binding the emission overrides leads
    /// its own place; any other continues through its solved lender, and
    /// one without a lender is led by its liveness leader. A projection
    /// read materialized later as an alias of its representative continues
    /// through that representative instead, which reaches the same
    /// overrides on the way to the parameter.
    fn placeLeader(self: *const ParamEmissionPlaces, leaders: *std.AutoHashMapUnmanaged(u32, u32), local: LIR.LocalId) Allocator.Error!LIR.LocalId {
        const slot = try leaders.getOrPut(self.gpa, @backingInt(local));
        if (slot.found_existing) return @fromBackingInt(slot.value_ptr.*);
        var cursor = local;
        var steps: usize = 0;
        const leader = while (true) {
            if (self.overridden(cursor)) break cursor;
            cursor = self.solution.borrowSourceOf(cursor) orelse break self.solution.leaderOf(cursor);
            steps += 1;
            if (steps > self.store.localCount()) dismantleInvariant("ARC dismantle ownership-place borrow chain contained a cycle");
        };
        slot.value_ptr.* = @backingInt(leader);
        return leader;
    }

    /// Whether `local`'s value lives in the ownership place led by `place`:
    /// a borrow with several lenders lives in the place of each, as ARC's
    /// ownership-place query counts it.
    fn inPlace(self: *const ParamEmissionPlaces, leaders: *std.AutoHashMapUnmanaged(u32, u32), local: LIR.LocalId, place: LIR.LocalId) Allocator.Error!bool {
        if (try self.placeLeader(leaders, local) == place) return true;
        const extra_anchors = self.solution.extraAnchorsOf(local);
        if (extra_anchors.len == 0 or !self.placeBindingBorrowed(local)) return false;
        for (extra_anchors) |anchor| {
            if (try self.placeLeader(leaders, anchor) == place) return true;
        }
        return false;
    }
};

/// Where a local's value comes from in the component being solved: the root
/// container it names a place of, the local whose unit holds it, and whether
/// a complete projection lies on the way. An absent root or owner means the
/// local's definitions disagree about it.
const PlaceOrigin = struct {
    root: OptionalU32,
    owner: OptionalU32,
    projected: bool,
};

/// The local whose unit a borrowed complete projection moves, from the
/// component's solved places, or null when `local` is no such projection.
fn projectionUnitFrom(
    solution: *const arc_solve.Solution,
    component_places: *const std.AutoHashMapUnmanaged(u32, PlaceOrigin),
    local: LIR.LocalId,
) ?LIR.LocalId {
    if (!solution.isBorrowed(local) or solution.isJoinParam(local)) return null;
    const origin = component_places.get(@backingInt(local)) orelse return null;
    if (origin.root == .none or !origin.projected) return null;
    return @fromBackingInt(origin.owner.get() orelse return null);
}

/// Whether an emission of `proc` that owns its parameter `root` (at
/// `root_position`) would keep
/// `root`'s ownership place after the call `call_stmt` passes it at
/// `position`: another operand of the call names the same place, or some
/// path from the call reaches a use of the place (`stmtPlaceUses`) before
/// a statement rebinds `root`. This is ARC's own admission test for an owned
/// variant whose callee takes a field: where it holds, ARC retains the place
/// and passes the callee a shared unit, so the owned variant gains nothing
/// from this call.
fn paramPlaceUsedAfterCall(
    gpa: Allocator,
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    result: *const Dismantles,
    rc_local: []const bool,
    scratch: *ForwardScratch,
    proc: LIR.LirProcSpecId,
    root: LIR.LocalId,
    root_position: usize,
    component_places: *const std.AutoHashMapUnmanaged(u32, PlaceOrigin),
    call_stmt: LIR.CFStmtId,
    position: usize,
) Error!bool {
    var sig = solution.sigOf(proc);
    sig.borrowed_params &= ~(arc_sig.paramBit(root_position) orelse dismantleInvariant("ARC dismantle parameter benefit beyond the tracked positions"));
    scratch.place_carriers.clearRetainingCapacity();
    for (solution.tailCallsOf(proc)) |*tail_call| {
        const tail_args = store.getLocalSpan(store.getCFStmtImmediate(tail_call.stmt).assign_call.args);
        for (0..@min(GuardedList.borrowLen(tail_args), arc_sig.tracked_param_count)) |carried| {
            const argument = GuardedList.at(tail_args, carried);
            if (!solution.isBorrowed(argument)) continue;
            if (tail_call.argumentOutlivesScc(carried, sig)) continue;
            if (projectionUnitFrom(solution, component_places, argument) != null) continue;
            try scratch.place_carriers.append(gpa, solution.unitLocalOf(argument));
        }
    }
    scratch.place_leaders.clearRetainingCapacity();
    const places = ParamEmissionPlaces{
        .store = store,
        .solution = solution,
        .result = result,
        .rc_local = rc_local,
        .proc = proc,
        .root = root,
        .sig = sig,
        .carriers = scratch.place_carriers.items,
        .gpa = gpa,
    };
    const leaders = &scratch.place_leaders;
    const place = try places.placeLeader(leaders, root);
    const call = store.getCFStmtImmediate(call_stmt).assign_call;
    const args = store.getLocalSpan(call.args);
    for (0..GuardedList.borrowLen(args)) |other| {
        if (other == position) continue;
        if (try places.inPlace(leaders, GuardedList.at(args, other), place)) return true;
    }

    if (scratch.joins_proc != OptionalU32.some(@backingInt(proc))) {
        scratch.joins.clear();
        try scratch.joins.collect(gpa, store, solution.procStatements(proc));
        scratch.joins_proc = .some(@backingInt(proc));
    }
    scratch.place_seen.clearRetainingCapacity();
    scratch.stack.clearRetainingCapacity();
    try scratch.stack.append(gpa, call.next);
    while (scratch.stack.pop()) |cursor| {
        if ((try scratch.place_seen.getOrPut(gpa, @backingInt(cursor))).found_existing) continue;
        scratch.place_uses.clearRetainingCapacity();
        const facts = try stmtPlaceUses(store, cursor, &places, gpa, &scratch.place_uses);
        if (facts.uses_every_place) return true;
        for (scratch.place_uses.items) |local| {
            if (try places.inPlace(leaders, local, place)) return true;
        }
        if (facts.rebinds == root) continue;
        scratch.successors.clearRetainingCapacity();
        try appendControlFlowSuccessors(store, &scratch.successors, cursor, &scratch.joins, gpa);
        try scratch.stack.appendSlice(gpa, scratch.successors.items);
    }
    return false;
}

/// Whether the call of a benefit edge is the last use of the parameter
/// place it passes, in an emission of `proc_index` owning that parameter,
/// memoized per call argument.
fn edgeIsLastUse(
    memo: *std.AutoHashMapUnmanaged(CallArg, bool),
    gpa: Allocator,
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    result: *const Dismantles,
    rc_local: []const bool,
    scratch: *ForwardScratch,
    component_places: *const std.AutoHashMapUnmanaged(u32, PlaceOrigin),
    edge: anytype,
    proc_index: u32,
) Error!bool {
    const key = CallArg{ .stmt = edge.call, .position = edge.position };
    if (memo.get(key)) |last| return last;
    const used = try paramPlaceUsedAfterCall(gpa, store, solution, result, rc_local, scratch, @fromBackingInt(proc_index), @fromBackingInt(edge.root), edge.source % arc_sig.tracked_param_count, component_places, edge.call, edge.position);
    try memo.put(gpa, key, !used);
    return !used;
}

/// The pieces a whole move gives up whose slots the
/// receiving callee position takes in its owned emission. A callee of the
/// component being solved publishes its slots with the component, so only
/// a final callee's are known. The callee's slots name the container's
/// only where the two hold their refcounted units at the same slots (a
/// dynamic product's layout can differ from the concrete one passed to it
/// and still do so); a parameter of any other ownership structure, such as
/// one that boxes fields the container stores inline, is fed nothing the
/// caller can name.
fn moveFeedsTakes(
    gpa: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    benefit_slots: *const std.AutoHashMapUnmanaged(u32, []const SlotRange),
    component_of_proc: []const u32,
    component: usize,
    pieces: []const SlotRange,
    site: SolvedMoveSite,
) Error!u64 {
    if (site.mask == 0) return 0;
    // An owned binding of a part holds the only unit of what the part gives
    // up, as a take's does.
    if (site.at_read) return site.mask;
    const stmt = store.getCFStmtImmediate(site.stmt);
    if (stmt.* != .assign_call) return 0;
    const call = stmt.assign_call;
    if (component_of_proc[@backingInt(call.proc)] == component) return 0;
    const slots = benefit_slots.get(@intCast(@backingInt(call.proc) * arc_sig.tracked_param_count + site.position)) orelse return 0;
    const params = store.getLocalSpan(store.getProcSpecImmediate(call.proc).args);
    const param_fields = ProductFields.of(store, layouts, GuardedList.at(params, site.position)) orelse
        dismantleInvariant("ARC dismantle whole move passed a container to a parameter that is no product");
    const container_fields = ProductFields.of(store, layouts, site.value).?;
    if (param_fields.slotCount() != container_fields.slotCount()) return 0;
    const slot_base = if (site.part) |part| part.base else 0;
    var param_rc = std.ArrayList(layout_mod.Store.RcSlot).empty;
    defer param_rc.deinit(gpa);
    var container_rc = std.ArrayList(layout_mod.Store.RcSlot).empty;
    defer container_rc.deinit(gpa);
    try param_fields.appendRcSlots(gpa, &param_rc);
    try container_fields.appendRcSlots(gpa, &container_rc);
    if (param_rc.items.len != container_rc.items.len) return 0;
    std.sort.pdq(layout_mod.Store.RcSlot, param_rc.items, {}, rcSlotBefore);
    std.sort.pdq(layout_mod.Store.RcSlot, container_rc.items, {}, rcSlotBefore);
    for (param_rc.items, container_rc.items) |param_slot, container_slot| {
        if (param_slot.slot != container_slot.slot) return 0;
    }
    var mask: u64 = 0;
    for (pieces, 0..) |piece, index| {
        const bit = @as(u64, 1) << @intCast(index);
        if ((site.mask & bit) == 0) continue;
        for (slots) |range| {
            if (slot_base + range.first < piece.end() and piece.first < slot_base + range.end()) {
                mask |= bit;
                break;
            }
        }
    }
    return mask;
}

fn rcSlotBefore(_: void, a: layout_mod.Store.RcSlot, b: layout_mod.Store.RcSlot) bool {
    return a.slot < b.slot;
}

/// Adds the sorted disjoint `slots` to the benefit slots of `key`, recording
/// the previous slots for undo. Returns whether the slots grew.
fn addBenefitSlots(
    gpa: Allocator,
    arena: Allocator,
    table: *std.AutoHashMapUnmanaged(u32, []const SlotRange),
    undo: anytype,
    key: u32,
    slots: []const SlotRange,
) Error!bool {
    if (slots.len == 0) return false;
    const previous = table.get(key);
    const existing: []const SlotRange = previous orelse &.{};
    var merged = std.ArrayList(SlotRange).empty;
    var left: usize = 0;
    var right: usize = 0;
    while (left < existing.len or right < slots.len) {
        const next = if (right == slots.len or (left < existing.len and existing[left].first <= slots[right].first)) blk: {
            left += 1;
            break :blk existing[left - 1];
        } else blk: {
            right += 1;
            break :blk slots[right - 1];
        };
        if (merged.items.len != 0 and merged.items[merged.items.len - 1].end() >= next.first) {
            const last = &merged.items[merged.items.len - 1];
            last.count = @max(last.end(), next.end()) - last.first;
        } else {
            try merged.append(arena, next);
        }
    }
    var covered_before: u64 = 0;
    for (existing) |range| covered_before += range.count;
    var covered_after: u64 = 0;
    for (merged.items) |range| covered_after += range.count;
    if (covered_after == covered_before) return false;
    try undo.append(gpa, .{ .benefit_slots = .{ .key = key, .previous = previous } });
    try table.put(gpa, key, merged.items);
    return true;
}

/// Whether every forest member among `operands` carries the parameter's
/// whole unit into the aggregate, which consumes it.
fn aggregateMovesWhole(
    solution: *const arc_solve.Solution,
    analysis: *const Analysis,
    forest_mark: []const bool,
    root: u32,
    operands: anytype,
) bool {
    var found = false;
    for (0..GuardedList.borrowLen(operands)) |index| {
        const operand = GuardedList.at(operands, index);
        if (!forest_mark[@backingInt(operand)]) continue;
        if (found or !carriesReadValue(analysis, solution, operand, root, .unboxed)) return false;
        found = true;
    }
    return found;
}

/// Collects the borrow forest of `root` into `forest` and marks each member in
/// `forest_mark`: the binding itself and every binding borrowed onward from it.
/// A read through a view is a read of the view's container in its own right,
/// with its own slots and observations. When `root` is itself a view of that
/// container, the forest stops there. Any other root lent the container, so
/// the read observes what the root borrows too and belongs to the forest.
fn collectBorrowForest(
    gpa: Allocator,
    store: *const LirStore,
    analysis: *const Analysis,
    borrow_child_heads: []const OptionalU32,
    borrow_child_edges: []const BorrowChildEdge,
    borrow_stack: *std.ArrayList(u32),
    forest: *std.ArrayList(u32),
    forest_mark: []bool,
    root: u32,
) Error!void {
    const root_local: LIR.LocalId = @fromBackingInt(root);
    const root_container: ?LIR.LocalId = if (analysis.isView(root_local)) analysis.resolveRoot(root_local) else null;
    forest.clearRetainingCapacity();
    borrow_stack.clearRetainingCapacity();
    try borrow_stack.append(gpa, root);
    forest_mark[root] = true;
    var borrow_steps: usize = 0;
    while (borrow_stack.pop()) |borrower| {
        borrow_steps += 1;
        if (borrow_steps > store.localCount()) dismantleInvariant("ARC dismantle borrow forest contained a cycle");
        try forest.append(gpa, borrower);
        var child = borrow_child_heads[borrower];
        while (child.get()) |child_index| {
            const child_edge = borrow_child_edges[child_index];
            if (!forest_mark[child_edge.local]) {
                const lender = if (analysis.materialized_lenders.count() == 0) null else analysis.materialized_lenders.get(child_edge.local);
                if (if (lender) |parent| parent == borrower else !analysis.read_through_view[child_edge.local] or
                    root_container != analysis.resolveRoot(@fromBackingInt(borrower)))
                {
                    forest_mark[child_edge.local] = true;
                    try borrow_stack.append(gpa, child_edge.local);
                }
            }
            child = child_edge.next;
        }
    }
}

/// Whether any mention of a member of the marked borrow forest of `root` is a
/// consuming operand: the forest's binding then carries its field to an owned
/// consumer. A binding that holds its field from its read on carries it there
/// through boxed payloads too, which then hold it in turn. A callee that
/// receives only some pieces of `part` takes them where it is called, so it
/// needs no binding to hold the rest.
fn forestHasOperandSite(
    store: *const LirStore,
    solution: *const arc_solve.Solution,
    owner: LIR.LirProcSpecId,
    analysis: *const Analysis,
    param_benefits: []const arc_sig.ParamMask,
    rc_local: []const bool,
    forest: []const u32,
    forest_mark: []const bool,
    root: u32,
    chain: ValueChain,
    part: ?PartRead,
) bool {
    for (forest) |borrower| {
        for (analysis.mentions.group(borrower)) |mention| {
            const stmt: LIR.CFStmtId = @fromBackingInt(mention);
            const use = operandSiteUse(store, solution, analysis, owner, param_benefits, rc_local, forest_mark, root, stmt, chain) orelse continue;
            if (part) |read| {
                if (solution.namesValueOf(@fromBackingInt(borrower), read.read.target) and read.calls.receivesSome(read.read, read.bit, stmt, use.operand)) continue;
            }
            return true;
        }
    }
    return false;
}

/// Whether a member of the marked borrow forest is returned. In an owned
/// emission of a procedure whose borrowed return its parameter lends, that
/// return owns its value, so it consumes the field the forest reads.
fn forestReturns(store: *const LirStore, solution: *const arc_solve.Solution, analysis: *const Analysis, forest: []const u32, forest_mark: []const bool, root: u32) bool {
    for (forest) |borrower| {
        for (analysis.mentions.group(borrower)) |mention| {
            const stmt = store.getCFStmtImmediate(@fromBackingInt(mention));
            if (stmt.* == .ret and forest_mark[@backingInt(stmt.ret.value)] and carriesReadValue(analysis, solution, stmt.ret.value, root, .through_boxes)) return true;
        }
    }
    return false;
}

/// A reachable reference read that can carry its source's ownership root: a
/// borrowed same-layout alias or an ownership-complete projection.
const ProjectionEdge = struct {
    source: LIR.LocalId,
    target: LIR.LocalId,
    stmt: LIR.CFStmtId,
    is_projection: bool,
    /// The read's target is one of `BoxedPayloads`.
    in_box: bool,
};

/// Whether `assign` binds, without a unit of its own, a record that stores
/// several units, read out of a record's field. Such a read is a view of the
/// slots it covers, even where those are every slot of the record it reads:
/// each of its fields leaves or stays in that record on its own. A record
/// storing one unit has nothing to divide, so its unit is the whole read's.
fn readsRecordView(store: *const LirStore, layouts: *const layout_mod.Store, solution: *const arc_solve.Solution, assign: anytype) bool {
    return assign.op.kind == .field and
        solution.isBorrowed(assign.target) and
        layouts.getLayout(store.getLocal(assign.op.source).layout_idx).tag == .struct_ and
        storesSeveralUnits(layouts, store.getLocal(assign.target).layout_idx);
}

/// The outermost record whose every unit `record` holds, where `record` is a
/// view read out of one through fields alone. A record can lend another one
/// only as a field, under another name, or as what a call returns, and that
/// last one can lie anywhere in the first.
fn coveredRecord(store: *const LirStore, layouts: *const layout_mod.Store, solution: *const arc_solve.Solution, record: LIR.LocalId) LIR.LocalId {
    var covered = record;
    while (solution.isBorrowed(covered) and !solution.multiple_definitions.isSet(@backingInt(covered))) {
        const source = solution.borrow_source[@backingInt(covered)].get() orelse break;
        const outer = store.getLocal(@fromBackingInt(source));
        const inner = store.getLocal(covered);
        if (outer.product != .none or inner.product != .none) break;
        if (solution.isBorrowedCallResult(covered)) break;
        if (solution.alias_source[@backingInt(covered)].get() != source and
            (layouts.getLayout(inner.layout_idx).tag != .struct_ or !onlyFieldIs(layouts, outer.layout_idx, inner.layout_idx))) break;
        covered = @fromBackingInt(source);
    }
    return covered;
}

/// Whether every refcounted unit of the struct layout `outer` is in one field,
/// of layout `field_layout`.
fn onlyFieldIs(layouts: *const layout_mod.Store, outer: layout_mod.Idx, field_layout: layout_mod.Idx) bool {
    const layout = layouts.getLayout(outer);
    if (layout.tag != .struct_) return false;
    const info = layouts.getStructInfo(layout);
    var holds = false;
    for (0..info.fields.len) |index| {
        const field = info.fields.get(@intCast(index));
        if (field.is_padding or !layouts.layoutContainsRefcounted(layouts.getLayout(field.layout))) continue;
        if (holds or field.layout != field_layout) return false;
        holds = true;
    }
    return holds;
}

/// Whether a struct layout stores more than one refcounted unit, counting the
/// ones inside its nested structs.
fn storesSeveralUnits(layouts: *const layout_mod.Store, layout_idx: layout_mod.Idx) bool {
    var current = layouts.getLayout(layout_idx);
    while (current.tag == .struct_) {
        const info = layouts.getStructInfo(current);
        var only: ?layout_mod.Layout = null;
        for (0..info.fields.len) |index| {
            const field = info.fields.get(@intCast(index));
            if (field.is_padding) continue;
            const field_layout = layouts.getLayout(field.layout);
            if (!layouts.layoutContainsRefcounted(field_layout)) continue;
            if (only != null) return true;
            only = field_layout;
        }
        current = only orelse return false;
    }
    return false;
}

fn projectionEdgeOf(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    solution: *const arc_solve.Solution,
    stmt_id: LIR.CFStmtId,
    assign: anytype,
) ?ProjectionEdge {
    // The access path and its representative describe the binding, not just
    // this arrival. A cell with different definitions starts a new root;
    // the projection on this edge can still transfer its unit at this read.
    if (solution.multiple_definitions.isSet(@backingInt(assign.target))) return null;
    if (solution.isRepresentationField(assign.target)) return null;
    if (readsRecordView(store, layouts, solution, assign)) return null;
    const source: LIR.LocalId, const is_projection: bool = switch (assign.op.kind) {
        .local => blk: {
            if (!solution.isBorrowed(assign.target)) return null;
            if (store.getLocal(assign.op.source).layout_idx != store.getLocal(assign.target).layout_idx) return null;
            break :blk .{ assign.op.source, false };
        },
        .field, .tag_payload, .tag_payload_struct => blk: {
            const projection = encodeProjection(assign.op).?;
            const local = switch (assign.op.kind) {
                inline .field, .tag_payload, .tag_payload_struct => assign.op.source,
                .local, .discriminant, .list_reinterpret, .nominal => unreachable, // the enclosing prong matched only field and tag-payload kinds
            };
            if (!projectionOwnsAllRc(store, layouts, local, assign.target, projection)) return null;
            break :blk .{ local, true };
        },
        .discriminant, .list_reinterpret, .nominal => return null,
    };
    return .{ .source = source, .target = assign.target, .stmt = stmt_id, .is_projection = is_projection, .in_box = readsPayloadInBox(store, solution, stmt_id) };
}

/// The root whose whole unit each projection edge's target can carry, or none.
fn solveProjectedRoots(
    solution: *const arc_solve.Solution,
    is_param: []const bool,
    boxed_payloads: *const BoxedPayloads,
    projection_edges: []const ProjectionEdge,
    root_ambiguous: *std.DynamicBitSetUnmanaged,
    projected_root: []OptionalU32,
) void {
    var projection_changed = true;
    while (projection_changed) {
        projection_changed = false;
        for (projection_edges) |edge| {
            // A boxed payload is a root: what is read out of it moves the
            // unit it holds, not the unit of the union around it.
            if (edge.in_box) continue;
            const source_index = @backingInt(edge.source);
            const target_index = @backingInt(edge.target);
            if (root_ambiguous.isSet(target_index)) continue;
            const source_unit = solution.unitLocalOf(edge.source);
            const source_owned = !solution.isBorrowed(source_unit);
            if (!source_owned and root_ambiguous.isSet(source_index)) {
                root_ambiguous.set(target_index);
                projected_root[target_index] = .none;
                projection_changed = true;
                continue;
            }
            const source_root: OptionalU32 = if (source_owned)
                (if (edge.is_projection) .some(@backingInt(source_unit)) else .none)
            else if (projected_root[source_index] != .none)
                projected_root[source_index]
            else if (edge.is_projection and (is_param[@backingInt(source_unit)] or solution.isJoinParam(source_unit) or boxed_payloads.contains(@backingInt(source_unit))))
                .some(@backingInt(source_unit))
            else
                .none;
            if (source_root == .none) continue;
            if (projected_root[target_index] == .none) {
                projected_root[target_index] = source_root;
                projection_changed = true;
            } else if (projected_root[target_index] != source_root) {
                root_ambiguous.set(target_index);
                projected_root[target_index] = .none;
                projection_changed = true;
            }
        }
    }
}

const PlaceEdgeKind = union(enum) {
    alias,
    projection: u32,
};

/// One edge of the ownership-place graph: a borrowed alias sharing its
/// source's unit, or an ownership-complete projection of its source.
const PlaceLink = struct {
    source: u32,
    target: u32,
    kind: PlaceEdgeKind,
};

fn placeLinkOf(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    solution: *const arc_solve.Solution,
    stmt_index: u32,
    assign: anytype,
) ?PlaceLink {
    if (solution.isRepresentationField(assign.target)) return null;
    // A view denotes slots of its root, never the root's unit.
    if (readsRecordView(store, layouts, solution, assign)) return null;
    const source: LIR.LocalId, const kind: PlaceEdgeKind = switch (assign.op.kind) {
        .local => blk: {
            if (!solution.isBorrowed(assign.target)) return null;
            if (solution.unitLocalOf(assign.target) != solution.unitLocalOf(assign.op.source)) return null;
            break :blk .{ assign.op.source, .alias };
        },
        .field, .tag_payload, .tag_payload_struct => blk: {
            const projection = encodeProjection(assign.op).?;
            const projection_source = switch (assign.op.kind) {
                inline .field, .tag_payload, .tag_payload_struct => assign.op.source,
                .local, .discriminant, .list_reinterpret, .nominal => unreachable, // the enclosing prong matched only field and tag-payload kinds
            };
            if (!projectionOwnsAllRc(store, layouts, projection_source, assign.target, projection)) return null;
            // An owned part of a view that covers its record moves the unit of
            // the record.
            const place_source = if (solution.isBorrowed(assign.target)) projection_source else coveredRecord(store, layouts, solution, projection_source);
            break :blk .{ place_source, .{ .projection = stmt_index } };
        },
        .discriminant, .list_reinterpret, .nominal => return null,
    };
    return .{ .source = @backingInt(source), .target = @backingInt(assign.target), .kind = kind };
}

/// One definition that can change the value read from a root.
const Rebind = struct {
    target: LIR.LocalId,
    stmt: LIR.CFStmtId,
};

/// A reachable reference read whose place link is read after projection
/// aliases are materialized. Only a read carrying a projection edge can be
/// rewritten into an alias, so every other read keeps the link computed here.
const PlaceRead = struct {
    stmt: u32,
    link: ?PlaceLink,
};

/// Facts of the reachable statements in one statement-id range. Each fact
/// depends only on its own statement, the store, and the solution, so ranges
/// are independent executor tasks. Concatenating ranges in order lists every
/// fact in ascending statement order, exactly as one whole-store scan would.
const StatementFacts = struct {
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    solution: *const arc_solve.Solution,
    reachable: *const std.bit_set.DynamicBitSetUnmanaged,
    start: u32,
    end: u32,
    allocator: Allocator,
    /// Join cells written by an `initialize_join_param` statement.
    join_init_targets: std.ArrayList(LIR.LocalId) = .empty,
    /// Writes to a cell. A direct assignment into a join parameter changes
    /// its value just as an explicit `set_local` initializer does.
    rebinds: std.ArrayList(Rebind) = .empty,
    projection_edges: std.ArrayList(ProjectionEdge) = .empty,
    place_reads: std.ArrayList(PlaceRead) = .empty,
    calls: std.ArrayList(LIR.CFStmtId) = .empty,
    /// Joins some of whose parameters borrow from what they are given.
    merging_joins: std.ArrayList(LIR.CFStmtId) = .empty,
    failed: bool = false,
    completed: bool = false,

    fn deinit(self: *StatementFacts) void {
        self.join_init_targets.deinit(self.allocator);
        self.rebinds.deinit(self.allocator);
        self.projection_edges.deinit(self.allocator);
        self.place_reads.deinit(self.allocator);
        self.calls.deinit(self.allocator);
        self.merging_joins.deinit(self.allocator);
    }

    const WriteSite = struct {
        facts: *StatementFacts,
        stmt: LIR.CFStmtId,

        fn note(site: WriteSite, target: LIR.LocalId) Error!void {
            if (site.facts.solution.multiple_definitions.isSet(@backingInt(target))) {
                try site.facts.rebinds.append(site.facts.allocator, .{ .target = target, .stmt = site.stmt });
            }
        }
    };

    fn collect(self: *StatementFacts, allocator: Allocator) Error!void {
        self.allocator = allocator;
        var index = self.start;
        while (index < self.end) : (index += 1) {
            if (!self.reachable.isSet(index)) continue;
            const stmt_id: LIR.CFStmtId = @fromBackingInt(@intCast(index));
            const node = self.store.getCFStmtImmediate(stmt_id).*;
            // A join declares its cells; its incoming edges do the writing.
            if (node != .join and node != .set_local) {
                try body_clone.tryForEachStmtDef(self.store, node, WriteSite{ .facts = self, .stmt = stmt_id }, WriteSite.note);
            }
            switch (node) {
                .set_local => |stmt| {
                    try self.rebinds.append(allocator, .{ .target = stmt.target, .stmt = stmt_id });
                    if (stmt.mode == .initialize_join_param) try self.join_init_targets.append(allocator, stmt.target);
                },
                .assign_ref => |stmt| {
                    const projection = projectionEdgeOf(self.store, self.layouts, self.solution, stmt_id, stmt);
                    if (projection) |edge| try self.projection_edges.append(allocator, edge);
                    const link = placeLinkOf(self.store, self.layouts, self.solution, index, stmt);
                    if (projection != null or link != null) try self.place_reads.append(allocator, .{ .stmt = index, .link = link });
                },
                .assign_call => try self.calls.append(allocator, stmt_id),
                .join => |join| {
                    const params = self.store.getLocalSpan(join.params);
                    for (0..GuardedList.borrowLen(params)) |position| {
                        if (self.solution.mergeSourcesOf(GuardedList.at(params, position)).len == 0) continue;
                        try self.merging_joins.append(allocator, stmt_id);
                        break;
                    }
                },
                .init_uninitialized,
                .assign_literal,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_low_level,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .jump,
                .ret,
                .crash,
                .dyn,
                => {},
            }
        }
    }

    fn run(opaque_context: *anyopaque, worker: TaskExecutor.Worker) ?*anyopaque {
        const self: *StatementFacts = @ptrCast(@alignCast(opaque_context));
        self.collect(worker.allocator) catch {
            self.failed = true;
        };
        return self;
    }
};

/// Statement ids per fact range. A fixed width makes the task set a function
/// of the store alone, independent of how many lanes run it.
const statement_facts_range_size = 8192;

/// Executor tasks of one `compute` call.
pub const TaskMetrics = struct {
    submitted: u64 = 0,
    committed: u64 = 0,
};

/// How `compute` schedules its statement-range tasks.
pub const ComputeOptions = struct {
    executor: ?*const TaskExecutor.Executor = null,
    metrics: ?*TaskMetrics = null,
};

/// Collect every range's facts, on the executor's lanes when one is given.
/// Submission failures stop admission, not draining: every accepted range
/// finishes before its owner can be released.
fn collectStatementFacts(
    gpa: Allocator,
    ranges: []StatementFacts,
    options: ComputeOptions,
) Error!void {
    const executor = options.executor orelse {
        for (ranges) |*range| try range.collect(gpa);
        return;
    };
    var session = try executor.begin();
    var submitted: usize = 0;
    var received: usize = 0;
    var failed = false;
    while (received < submitted or (!failed and submitted < ranges.len)) {
        while (!failed and submitted < ranges.len and session.canSubmit()) {
            session.submit(.{ .id = submitted, .context = &ranges[submitted], .run = StatementFacts.run }) catch {
                failed = true;
                break;
            };
            submitted += 1;
            if (options.metrics) |metrics| metrics.submitted += 1;
        }
        if (received < submitted) {
            const completion = session.receive();
            if (completion.id >= submitted or completion.worker_id >= executor.lane_count) {
                dismantleInvariant("ARC dismantle received invalid task identity");
            }
            const range = &ranges[completion.id];
            if (range.completed or completion.value != @as(*anyopaque, @ptrCast(range))) {
                dismantleInvariant("ARC dismantle received invalid task completion");
            }
            range.completed = true;
            received += 1;
            if (range.failed) {
                failed = true;
            } else if (options.metrics) |metrics| {
                metrics.committed += 1;
            }
        }
    }
    session.end();
    if (failed) return error.OutOfMemory;
}

/// Items grouped by call-graph component, each group in the items' original
/// relative order.
const ComponentBuckets = struct {
    starts: []u32,
    items: []u32,

    fn build(allocator: Allocator, component_count: usize, keys: []const u32, values: []const u32) Error!ComponentBuckets {
        const starts = try allocator.alloc(u32, component_count + 1);
        @memset(starts, 0);
        for (keys) |key| starts[key + 1] += 1;
        for (1..starts.len) |index| starts[index] += starts[index - 1];
        const items = try allocator.alloc(u32, keys.len);
        const fill = try allocator.dupe(u32, starts[0..component_count]);
        for (keys, values) |key, value| {
            items[fill[key]] = value;
            fill[key] += 1;
        }
        return .{ .starts = starts, .items = items };
    }

    fn of(self: ComponentBuckets, component: usize) []const u32 {
        return self.items[self.starts[component]..self.starts[component + 1]];
    }
};

/// Whether a read whose source belongs to view `through` goes through a view
/// in `held` on its way out to `stop`, the view whose container is being
/// solved (null for any other container).
fn readsThroughHeldView(analysis: *const Analysis, held: *const std.AutoHashMapUnmanaged(u32, void), through: OptionalU32, stop: OptionalU32) bool {
    var next_view = through.get();
    while (next_view) |view| : (next_view = analysis.view_parent.get(view).get()) {
        if (stop == OptionalU32.some(view)) break;
        if (held.contains(view)) return true;
    }
    return false;
}

/// The slots from the first piece in `mask` to the last.
fn maskRange(pieces: []const SlotRange, mask: u64) SlotRange {
    const first = pieces[@ctz(mask)].first;
    return .{ .first = first, .count = pieces[63 - @clz(mask)].end() - first };
}

/// The slots of container `local` a whole use of it reads, or null when it
/// may read every slot: a direct call reads the slots its callee reads of
/// each position it passes the container to (design.md "Borrowed Read
/// Slots"). A frame-replacing call moves every argument out of the frame it
/// replaces, so it reads every slot. A restitution boundary keeps the slots it
/// hands back.
fn wholeUseReads(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    solution: *const arc_solve.Solution,
    read_summary: *const arc_read_slots.Summary,
    analysis: *const Analysis,
    owner: LIR.LirProcSpecId,
    local: LIR.LocalId,
    stmt: LIR.CFStmtId,
) ?u64 {
    const node = store.getCFStmtImmediate(stmt);
    if (node.* == .jump) return solution.restitutionSlotsAt(stmt, local);
    if (node.* == .ret) {
        if (analysis.resolveRoot(node.ret.value) == local) return null;
        return solution.restitutionSlotsAt(stmt, local);
    }
    if (node.* != .assign_call) return null;
    const call = &node.assign_call;
    if (solution.tailCallAt(owner, stmt) != null) return null;
    const args = store.getLocalSpan(call.args);
    var read_slots: u64 = 0;
    var passed = false;
    for (0..GuardedList.borrowLen(args)) |position| {
        const arg = GuardedList.at(args, position);
        if (analysis.isView(arg) or analysis.resolveRoot(arg) != local) continue;
        if (!arc_read_slots.sameSlots(store, arg, local)) return null;
        read_slots |= read_summary.argReads(store, layouts, call, position) orelse return null;
        passed = true;
    }
    return if (passed) read_slots else null;
}

/// The slots of `read`'s binding, a product read out of a container, that `stmt`
/// reads where it passes the value to a direct call, or null when it may read
/// every slot, as for `wholeUseReads`. A binding whose slots are not those the
/// container holds for it is read as a whole.
fn partUseReads(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    solution: *const arc_solve.Solution,
    read_summary: *const arc_read_slots.Summary,
    owner: LIR.LirProcSpecId,
    read: Read,
    stmt: LIR.CFStmtId,
) ?u64 {
    const node = store.getCFStmtImmediate(stmt);
    if (node.* != .assign_call) return null;
    const call = &node.assign_call;
    const value = read.target;
    const slot_count = arc_read_slots.trackedSlotCount(store, layouts, value) orelse return null;
    if (solution.tailCallAt(owner, stmt) != null) return null;
    const args = store.getLocalSpan(call.args);
    var read_slots: u64 = 0;
    var passed = false;
    for (0..GuardedList.borrowLen(args)) |position| {
        if (!solution.namesValueOf(GuardedList.at(args, position), value)) continue;
        read_slots |= read_summary.argReads(store, layouts, call, position) orelse return null;
        passed = true;
    }
    if (!passed or (read_slots != 0 and slot_count != read.slots.count)) return null;
    return read_slots;
}

/// The pieces in `mask` that hold a slot in `read_slots`, the slots of a value
/// that start at `slot_base` among the container's.
fn partObservation(read_slots: u64, slot_base: u32, pieces: []const SlotRange, mask: u64) u64 {
    var observed: u64 = 0;
    var remaining = mask;
    while (remaining != 0) : (remaining &= remaining - 1) {
        const index: u6 = @intCast(@ctz(remaining));
        const piece = pieces[index];
        if ((SlotRange{ .first = piece.first - slot_base, .count = piece.count }).mask() & read_slots != 0) observed |= @as(u64, 1) << index;
    }
    return observed;
}

/// A read of a product out of the container being solved, and its pieces.
const PartRead = struct {
    calls: *const PartCalls,
    read: Read,
    bit: u64,
};

/// What the direct calls of one procedure read of the products it reads out of
/// the container being solved.
const PartCalls = struct {
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    solution: *const arc_solve.Solution,
    read_summary: *const arc_read_slots.Summary,
    owner: LIR.LirProcSpecId,
    pieces: []const SlotRange,
    /// The container is the payload of a tag union, whose fields move only as
    /// takes.
    in_union: bool,

    /// The pieces in `bit`, those `read` reads out of the container, that
    /// `stmt` observes through the binding of `read`.
    fn reads(self: *const PartCalls, read: Read, bit: u64, stmt: LIR.CFStmtId) u64 {
        const node = self.store.getCFStmtImmediate(stmt);
        // A borrowed alias copies the representation; its own uses observe
        // the pieces.
        if (node.* == .assign_ref and node.assign_ref.op.kind == .local and self.solution.isBorrowed(node.assign_ref.target)) return 0;
        const slots = partUseReads(self.store, self.layouts, self.solution, self.read_summary, self.owner, read, stmt) orelse return bit;
        return partObservation(slots, read.slots.first, self.pieces, bit);
    }

    /// Whether `stmt`, which passes `operand`, the binding of `read`, to a
    /// callee that consumes it, gives that callee units of only some of its
    /// pieces.
    fn receivesSome(self: *const PartCalls, read: Read, bit: u64, stmt: LIR.CFStmtId, operand: LIR.LocalId) bool {
        if (self.in_union or read.boxable or !partMoves(self.store, self.layouts, bit, operand)) return false;
        const received = self.reads(read, bit, stmt);
        return received != bit;
    }
};

/// The pieces a whole use reading `read_slots` (`wholeUseReads`) observes.
/// Bits outside `rc_mask` stay set: a whole use reads the container's inline
/// representation.
fn wholeUseObservation(read_slots: ?u64, pieces: []const SlotRange, rc_mask: u64) u64 {
    const slots = read_slots orelse return ~@as(u64, 0);
    var observed = ~rc_mask;
    for (pieces, 0..) |piece, index| {
        if (piece.mask() & slots != 0) observed |= @as(u64, 1) << @intCast(index);
    }
    return observed;
}

/// Append the bounds of the runs of `slots` to `bounds`.
fn appendRunBounds(gpa: Allocator, slots: u64, bounds: *std.ArrayList(u32)) Error!void {
    var edges = slots ^ (slots << 1);
    while (edges != 0) : (edges &= edges - 1) try bounds.append(gpa, @ctz(edges));
}

/// A container that receives the unit of a parameter of its procedure, whose
/// slots start at `slot_base` in the parameter.
const CarriedParam = struct {
    local: LIR.LocalId,
    entry: *arc_read_slots.Entry,
    slot_base: u32,
};

/// Where the slots of `local`, read out of `root` through some number of field
/// reads, start in `root`, or null when a read on the way is no field read, or
/// reads a field whose slots are not those of its value.
fn slotsReadFrom(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    projected_stmt: []const OptionalU32,
    local: LIR.LocalId,
    root: LIR.LocalId,
) ?u32 {
    var slot_base: u32 = 0;
    var cursor = local;
    while (cursor != root) {
        const stmt = store.getCFStmtImmediate(@fromBackingInt(projected_stmt[@backingInt(cursor)].get() orelse return null));
        const op = stmt.assign_ref.op;
        switch (op.kind) {
            .field => {
                const product = ProductFields.of(store, layouts, op.source) orelse return null;
                if (!arc_read_slots.sharesSlots(store, layouts, op.source, op.index, cursor)) return null;
                slot_base += product.slotBase(op.index);
            },
            .local => {},
            .nominal, .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret => return null,
        }
        cursor = op.source;
    }
    return slot_base;
}

/// Commit `param` to `containers` as a container that arrives holding only
/// its slots `held`, in the emissions its procedure owns it in.
fn dismantleArrivingParam(
    gpa: Allocator,
    arena: Allocator,
    containers: *collections.DenseMap(LIR.LocalId, Container),
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    param: LIR.LocalId,
    held: u64,
) Error!void {
    if (containers.getPtr(param)) |container| {
        for (container.pieces, 0..) |piece, index| {
            if (piece.mask() & held == 0) container.full_mask &= ~(@as(u64, 1) << @intCast(index));
        }
        return;
    }
    const refcounted = try arc_read_slots.refcountedSlots(gpa, store, layouts, param);
    const pieces = try arena.alloc(SlotRange, @popCount(refcounted));
    var full_mask: u64 = 0;
    var remaining = refcounted;
    for (pieces, 0..) |*piece, index| {
        piece.* = .{ .first = @ctz(remaining), .count = 1 };
        if (piece.mask() & held != 0) full_mask |= @as(u64, 1) << @intCast(index);
        remaining &= remaining - 1;
    }
    try containers.put(param, .{ .layout_idx = store.getLocal(param).layout_idx, .pieces = pieces, .full_mask = full_mask });
}

/// A reachable statement naming the candidate, which places it in its
/// procedure's call-graph component, or null for a candidate with no
/// occurrence (which never commits a plan).
fn candidateStatement(candidate: *const Candidate) ?LIR.CFStmtId {
    if (candidate.reads.items.len != 0) return candidate.reads.items[0].stmt;
    if (candidate.equivalenced_reads.items.len != 0) return candidate.equivalenced_reads.items[0].read.stmt;
    if (candidate.whole_uses.items.len != 0) return candidate.whole_uses.items[0];
    if (candidate.def_count != 0) return candidate.def_stmt.get().?;
    if (candidate.join_starts.items.len != 0) return candidate.join_starts.items[0];
    return null;
}

/// The reads on the access path of a committed projected container. The
/// container's take moves the value of every read between it and its root
/// out of the root, so a later read canonicalized to one of those reads is an
/// alias of it, exactly as it is of a representative committing a plan of
/// its own.
const PathTakes = struct {
    marked: std.bit_set.DynamicBitSetUnmanaged,
    /// Representatives a deferred read was settled against while they held
    /// no take, in the current solve of the current call-graph component.
    /// Debug builds check that no such representative is marked afterward.
    settled_unheld: if (std.debug.runtime_safety) std.bit_set.DynamicBitSetUnmanaged else void,

    fn init(gpa: Allocator, local_count: usize) Error!PathTakes {
        var marked = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(gpa, local_count);
        errdefer marked.deinit(gpa);
        return .{
            .marked = marked,
            .settled_unheld = if (std.debug.runtime_safety) try std.bit_set.DynamicBitSetUnmanaged.initEmpty(gpa, local_count) else {},
        };
    }

    fn deinit(self: *PathTakes, gpa: Allocator) void {
        self.marked.deinit(gpa);
        if (std.debug.runtime_safety) self.settled_unheld.deinit(gpa);
    }

    fn isMarked(self: *const PathTakes, local: u32) bool {
        return self.marked.isSet(local);
    }

    fn mark(self: *PathTakes, local: u32) void {
        if (std.debug.runtime_safety) {
            if (self.settled_unheld.isSet(local)) {
                dismantleInvariant("ARC dismantle marked an access path after a deferred read settled against it");
            }
        }
        self.marked.set(local);
    }

    fn unmark(self: *PathTakes, local: LIR.LocalId) void {
        self.marked.unset(@backingInt(local));
    }

    fn settleUnheld(self: *PathTakes, representative: LIR.LocalId) void {
        if (std.debug.runtime_safety) self.settled_unheld.set(@backingInt(representative));
    }

    /// A retracted component solves its candidates again from scratch.
    fn retractSettlements(self: *PathTakes) void {
        if (std.debug.runtime_safety) self.settled_unheld.unsetAll();
    }
};

/// Whether a projection representative holds a committed take. Any
/// representative on the access path of a committed projected container
/// does. A struct representative also does when it commits a dismantle plan
/// of its own—either keyed directly by that struct or as the committed
/// `payload_view` dismantling a tag-union container. A tag-union
/// representative holds a take only through an access path: a container keyed
/// by a tag union belongs to the union root its payload view dismantles,
/// which is solved through that view and never in projection-representative
/// order.
fn representativeHoldsTake(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    analysis: *const Analysis,
    result: *const Dismantles,
    path_takes: *const PathTakes,
    representative: LIR.LocalId,
) bool {
    if (path_takes.isMarked(@backingInt(representative))) return true;
    if (layouts.getLayout(store.getLocal(representative).layout_idx).tag != .struct_) return false;
    if (result.containers.contains(representative) or
        result.owned_only_containers.contains(representative))
    {
        return true;
    }
    const view_root = analysis.view_root.items[@backingInt(analysis.resolveRoot(representative))].get() orelse return false;
    const container = result.containers.get(@fromBackingInt(view_root)) orelse return false;
    return container.payloadOf(representative) != null;
}

/// The place link a reference read has once projection aliases and rereads
/// are materialized: a projection whose representative holds a committed
/// take, and a committed reread, link as aliases of their representatives,
/// and every other read keeps its own link.
fn materializedPlaceLink(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    analysis: *const Analysis,
    solution: *const arc_solve.Solution,
    result: *const Dismantles,
    path_takes: *const PathTakes,
    projected_container: []const OptionalU32,
    projected_stmt: []const OptionalU32,
    reread_aliases: *const std.AutoArrayHashMapUnmanaged(u32, RereadAlias),
    read: PlaceRead,
) ?PlaceLink {
    const assign = store.getCFStmtImmediate(@fromBackingInt(read.stmt)).assign_ref;
    if (reread_aliases.get(read.stmt)) |alias| {
        return placeLinkOf(store, layouts, solution, read.stmt, .{ .target = assign.target, .op = LIR.RefOp.local(alias.representative) });
    }
    const target_index = @backingInt(assign.target);
    const representative = projected_container[target_index].get() orelse return read.link;
    if (representative == target_index or projected_stmt[target_index].get() != read.stmt) return read.link;
    const representative_local: LIR.LocalId = @fromBackingInt(representative);
    if (!representativeHoldsTake(store, layouts, analysis, result, path_takes, representative_local)) return read.link;
    // An owned target holds a unit of its own, so it starts its own place. The
    // solution learns of this alias only once every component is solved, so a
    // borrowed target links here without consulting its solved alias chain.
    if (!solution.isBorrowed(assign.target)) return null;
    return .{ .source = representative, .target = target_index, .kind = .alias };
}

/// Solve field takes and commit each component's base signatures before its
/// callers decide whether fields flow into owning operands.
pub fn compute(
    gpa: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    rc_local: []const bool,
    solution: *arc_solve.Solution,
    options: ComputeOptions,
) Error!Dismantles {
    var dismantles: Dismantles = undefined;
    try computeInto(gpa, store, layouts, rc_local, solution, options, &dismantles);
    return dismantles;
}

/// `compute`, writing its result to `out` on success. An unoptimized build
/// gives each error return its own copy of an error union's payload in the
/// frame, so a function this long that returned a `Dismantles` would spend
/// most of its stack on them.
fn computeInto(
    gpa: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    rc_local: []const bool,
    solution: *arc_solve.Solution,
    options: ComputeOptions,
    out: *Dismantles,
) Error!void {
    if (rc_local.len != store.localCount()) {
        dismantleInvariant("ARC dismantle resource table did not cover every local");
    }
    // Proc parameters are defined by the proc entry rather than a statement;
    // remember each parameter's body so its spine has a start. A local that
    // parameterizes more than one proc spec never dismantles.
    var param_bodies = collections.DenseMap(LIR.LocalId, collections.OptionalId(LIR.CFStmtId)).init(gpa);
    defer param_bodies.deinit();
    const is_param = try gpa.alloc(bool, store.localCount());
    defer gpa.free(is_param);
    @memset(is_param, false);
    var operand_reads = OperandReads{
        .holding = try gpa.alloc(u32, store.localCount()),
    };
    defer operand_reads.deinit(gpa);
    @memset(operand_reads.holding, 0);
    // Every argument a direct call takes records its call and every
    // source of a pure alias records the alias, so the writes reach most pages
    // of the local domain. The position is written with the call and read only
    // where a call was recorded.
    const carrying_stmt = try denseIndexColumn(gpa, store.localCount());
    defer gpa.free(carrying_stmt);
    var direct_call_position_by_arg = try collections.WriteFirstSlice(u8).init(gpa, store.localCount());
    defer direct_call_position_by_arg.deinit(gpa);
    for (0..store.procSpecCount()) |proc_index| {
        const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
        const body = proc.arcBody() orelse continue;
        const params = store.getLocalSpan(proc.args);
        for (0..GuardedList.borrowLen(params)) |position| {
            const param = GuardedList.at(params, position);
            is_param[@backingInt(param)] = true;
            const slot = try param_bodies.getOrPut(param);
            if (slot.found_existing) {
                slot.value_ptr.* = .none;
            } else {
                slot.value_ptr.* = .some(body);
            }
        }
    }

    // Establish reachability before classifying dismantle candidates. Complete
    // projection roots must be known at the candidate gate: a borrowed payload
    // struct can carry its parent's exact unit in an owned emission and is then
    // a real dismantlable container, rather than an independently borrowed
    // value with no unit to spend. The uniqueness solve already listed every
    // statement reachable from each procedure. Join identities belong to a
    // procedure, so the same lists name each statement's procedure. The
    // candidate's defining CFG statement identifies that procedure explicitly,
    // including dismantle temporaries that are deliberately absent from a
    // specialization frame.
    var reachable = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(gpa, store.cfStmtCount());
    defer reachable.deinit(gpa);
    // Every reachable statement records its first procedure.
    const stmt_proc = try denseIndexColumn(gpa, store.cfStmtCount());
    defer gpa.free(stmt_proc);
    // Statements reached by more than one procedure have no single owner.
    var shared_stmts = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(gpa, store.cfStmtCount());
    defer shared_stmts.deinit(gpa);
    var dominance = try ComponentDominance.init(gpa, store, solution, stmt_proc);
    defer dominance.deinit(gpa);
    for (0..store.procSpecCount()) |proc_index| {
        const proc: u32 = @intCast(proc_index);
        for (solution.procStatements(@fromBackingInt(proc))) |stmt_id| {
            const stmt_index = @backingInt(stmt_id);
            reachable.set(stmt_index);
            const owner = stmt_proc[stmt_index].get() orelse {
                stmt_proc[stmt_index] = .some(proc);
                continue;
            };
            if (owner != proc) {
                shared_stmts.set(stmt_index);
                dominance.unite(owner, proc);
            }
        }
    }

    // Every per-statement fact the whole-store passes below consume, gathered
    // in disjoint statement ranges off the coordinator.
    const range_count = @max(1, std.math.divCeil(usize, store.cfStmtCount(), statement_facts_range_size) catch unreachable); // the divisor is a nonzero constant and usize division cannot overflow
    const fact_ranges = try gpa.alloc(StatementFacts, range_count);
    defer gpa.free(fact_ranges);
    for (fact_ranges, 0..) |*range, index| {
        range.* = .{
            .store = store,
            .layouts = layouts,
            .solution = solution,
            .reachable = &reachable,
            .start = @intCast(@min(index * statement_facts_range_size, store.cfStmtCount())),
            .end = @intCast(@min((index + 1) * statement_facts_range_size, store.cfStmtCount())),
            .allocator = gpa,
        };
    }
    defer for (fact_ranges) |*range| range.deinit();
    try collectStatementFacts(gpa, fact_ranges, options);

    const explicit_init_join = try gpa.alloc(bool, store.localCount());
    defer gpa.free(explicit_init_join);
    @memset(explicit_init_join, false);
    for (fact_ranges) |range| {
        for (range.join_init_targets.items) |target| explicit_init_join[@backingInt(target)] = true;
    }

    // Rows reached by a projection edge from more than one root during the
    // fixpoint; such rows end with no root.
    var root_ambiguous = try std.DynamicBitSetUnmanaged.initEmpty(gpa, store.localCount());
    defer root_ambiguous.deinit(gpa);
    // Grouping by root below scans every row of this column and of
    // `projected_stmt`, and `projected_container` is scanned in full when
    // aliases are materialized, so all three are filled.
    const projected_root = try denseIndexColumn(gpa, store.localCount());
    defer gpa.free(projected_root);
    var projection_edge_count: usize = 0;
    for (fact_ranges) |range| projection_edge_count += range.projection_edges.items.len;
    var projection_edges = try std.ArrayList(ProjectionEdge).initCapacity(gpa, projection_edge_count);
    defer projection_edges.deinit(gpa);
    for (fact_ranges) |range| projection_edges.appendSliceAssumeCapacity(range.projection_edges.items);
    var boxed_payloads: BoxedPayloads = .empty;
    defer boxed_payloads.deinit(gpa);
    for (projection_edges.items) |edge| {
        if (edge.in_box) try boxed_payloads.put(gpa, @backingInt(edge.target), @backingInt(edge.source));
    }
    solveProjectedRoots(solution, is_param, &boxed_payloads, projection_edges.items, &root_ambiguous, projected_root);
    // Only ownership-complete projections have a source, and readers probe
    // single locals.
    var projection_source = try SparseIndexColumn.init(gpa, store.localCount());
    defer projection_source.deinit(gpa);
    // Each projected local's access-path parent: the local its ownership-
    // complete projection or borrowed same-value alias reads.
    const path_source = try denseIndexColumn(gpa, store.localCount());
    defer gpa.free(path_source);
    for (projection_edges.items) |edge| {
        if (edge.in_box) continue;
        path_source[@backingInt(edge.target)] = .some(@backingInt(edge.source));
        if (edge.is_projection) projection_source.items[@backingInt(edge.target)] = .some(@backingInt(edge.source));
    }
    var path_takes = try PathTakes.init(gpa, store.localCount());
    defer path_takes.deinit(gpa);
    const projected_container = try denseIndexColumn(gpa, store.localCount());
    defer gpa.free(projected_container);
    const projected_stmt = try denseIndexColumn(gpa, store.localCount());
    defer gpa.free(projected_stmt);
    for (projection_edges.items) |edge| projected_stmt[@backingInt(edge.target)] = .some(@backingInt(edge.stmt));
    // Compare only projections of the same explicit ownership root, rather
    // than scanning every local in the module for each projected container.
    var roots = try collections.CsrGroups(u32).fromIndices(gpa, store.localCount(), projected_root.len, .{
        .roots = projected_root,
        .stmts = projected_stmt,
    }, struct {
        fn key(context: anytype, index: usize) ?u32 {
            return if (context.stmts[index] == .none) null else context.roots[index].get();
        }
    }.key, true);
    defer roots.deinit(gpa);
    var writes_builder = collections.CsrGroups(LIR.CFStmtId).Builder.init(store.localCount());
    defer writes_builder.deinit(gpa);
    for (fact_ranges) |range| {
        for (range.rebinds.items) |rebind| try writes_builder.add(gpa, @backingInt(rebind.target), rebind.stmt);
    }
    var writes = try writes_builder.buildReversed(gpa);
    defer writes.deinit(gpa);
    writes_builder.deinit(gpa);
    var dense_writes = std.ArrayList(u32).empty;
    defer dense_writes.deinit(gpa);
    var rebind_memo = RebindMemo{};
    defer rebind_memo.deinit(gpa);
    for (0..roots.keyCount()) |root| {
        const members = roots.group(root);
        if (members.len == 0) continue;
        const root_writes = writes.group(root);
        rebind_memo.reset();
        for (members) |local_index| {
            const local: LIR.LocalId = @fromBackingInt(local_index);
            // Struct and tag-union reads both lie on access paths, so a later
            // complete read of either can alias an earlier one that a
            // container's take covers.
            const local_layout = layouts.getLayout(store.getLocal(local).layout_idx);
            if (local_layout.tag != .struct_ and local_layout.tag != .tag_union) continue;
            const target_stmt: LIR.CFStmtId = @fromBackingInt(projected_stmt[local_index].get().?);
            var representative: u32 = local_index;
            for (members) |other_index| {
                // A projection dominates itself and the representative it starts as.
                if (other_index == local_index) continue;
                const other: LIR.LocalId = @fromBackingInt(other_index);
                if (store.getLocal(other).layout_idx != store.getLocal(local).layout_idx) continue;
                const other_stmt: LIR.CFStmtId = @fromBackingInt(projected_stmt[other_index].get().?);
                if (!try dominance.dominates(gpa, other_stmt, target_stmt)) continue;
                if (try dominance.rebindOnPath(gpa, &rebind_memo, other_stmt, target_stmt, root_writes, &dense_writes)) continue;
                const representative_stmt: LIR.CFStmtId = @fromBackingInt(projected_stmt[representative].get().?);
                if (try dominance.dominates(gpa, other_stmt, representative_stmt)) {
                    representative = other_index;
                }
            }
            projected_container[local_index] = .some(representative);
        }
    }
    var analysis = Analysis{
        .gpa = gpa,
        .store = store,
        .layouts = layouts,
        .solution = solution,
        .rc_local = rc_local,
        .state = try gpa.alloc(State, store.localCount()),
        .alias_root = try .init(gpa, store.localCount()),
        .view_base = try gpa.alloc(u32, store.localCount()),
        .read_through_view = try gpa.alloc(bool, store.localCount()),
        .view_head = try .init(gpa, store.localCount()),
        .view_source = try .init(gpa, store.localCount()),
        .view_parent = try .init(gpa, store.localCount()),
        .view_candidates = .empty,
        // Only ownership-complete payload views of tag unions have a root,
        // and the candidate gate probes single locals.
        .view_root = try .init(gpa, store.localCount()),
        .union_roots = .empty,
        .candidates = .empty,
        .is_param = is_param,
        .projected_root = projected_root,
        .projection_source = projection_source.items,
        .boxed_payloads = &boxed_payloads,
        .projected_container = projected_container,
        .explicit_init_join = explicit_init_join,
        .mention_builder = .init(store.localCount()),
        .projection_alias_heads = try .init(gpa, store.localCount()),
    };
    defer analysis.deinit();
    @memset(analysis.state, .unknown);
    @memset(analysis.view_base, 0);
    @memset(analysis.read_through_view, false);

    // One linear scan over every reachable statement, classifying each
    // occurrence of each local. The order is one depth-first walk from every
    // procedure body, last procedure first, which classifies a statement
    // shared by several procedures on its first visit: each procedure's
    // statement list, last procedure first, skipping statements already
    // classified.
    var visited = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(gpa, store.cfStmtCount());
    defer visited.deinit(gpa);
    var proc_cursor = store.procSpecCount();
    while (proc_cursor > 0) {
        proc_cursor -= 1;
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(proc_cursor))));
        const proc_params = store.getLocalSpan(store.getProcSpecImmediate(proc_id).args);
        for (solution.procStatements(proc_id)) |current| {
            const stmt_index = @backingInt(current);
            if (visited.isSet(stmt_index)) continue;
            visited.set(stmt_index);
            try classifyStatement(&analysis, store, &operand_reads, carrying_stmt, &direct_call_position_by_arg, current);
            // A restitution boundary hands each restituted parameter's exact
            // entry unit back to the caller, so it is a whole use of that
            // parameter: no field take may run before it on any path. It uses a
            // record it hands back too, and a parameter partly in one, of which
            // it may keep only some slots (`wholeUseReads`).
            for (solution.restitutionPlacesAt(current)) |place| try analysis.useWholeAt(place, current);
            const restituted = solution.restitutionParamsAt(current);
            if (restituted == 0) continue;
            for (0..GuardedList.borrowLen(proc_params)) |position| {
                const bit = arc_sig.paramBit(position) orelse break;
                if ((restituted & bit) == 0) continue;
                try analysis.useWholeAt(GuardedList.at(proc_params, position), current);
            }
        }
    }

    // Record merged borrows (`join_param` and `borrow_many`) whose immediate
    // lender shares a candidate container's or tag-union root's whole unit, so
    // every mention of the merged borrow observes all fields of that container.
    // Merged borrows whose immediate lender is a field read or view instead
    // connect into that read's borrow forest below and observe only its slots.
    var merge_iter = solution.merge_sources.iterator();
    while (merge_iter.next()) |entry| {
        const merged: LIR.LocalId = @fromBackingInt(entry.key_ptr.*);
        const range = entry.value_ptr.*;
        for (solution.merge_source_items[range.start..][0..range.len]) |source| {
            const root = solution.unitLocalOf(source);
            const root_index = @backingInt(root);
            if (analysis.unionRootOf(root)) |union_index| {
                if (union_index == root_index) {
                    const union_entry = try analysis.unionEntryOf(union_index);
                    try union_entry.lent_results.append(analysis.gpa, merged);
                }
            }
            if (analysis.state[root_index] == .candidate) {
                if (analysis.candidates.getPtr(root_index)) |candidate| {
                    try candidate.lent_results.append(analysis.gpa, merged);
                }
            }
        }
    }

    // The solved borrow forest, edges reversed: every binding borrowed
    // through a candidate's field read observes that field at each of its
    // mentions, and so does every binding borrowed onward from it.
    var borrow_child_edges = std.ArrayList(BorrowChildEdge).empty;
    defer borrow_child_edges.deinit(gpa);
    // Every borrowed local with a lender links into its lender's chain, so
    // the heads are written across the local domain.
    const borrow_child_heads = try denseIndexColumn(gpa, store.localCount());
    defer gpa.free(borrow_child_heads);
    for (0..store.localCount()) |index| {
        const local: LIR.LocalId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        if (solution.borrowSourceOf(local)) |source| {
            const source_index = @backingInt(source);
            try borrow_child_edges.append(gpa, .{ .local = @intCast(index), .next = borrow_child_heads[source_index] });
            borrow_child_heads[source_index] = .some(@intCast(borrow_child_edges.items.len - 1));
        } else {
            for (solution.mergeSourcesOf(local)) |source| {
                const source_index = @backingInt(source);
                try borrow_child_edges.append(gpa, .{ .local = @intCast(index), .next = borrow_child_heads[source_index] });
                borrow_child_heads[source_index] = .some(@intCast(borrow_child_edges.items.len - 1));
            }
        }
    }
    var borrow_stack = std.ArrayList(u32).empty;
    defer borrow_stack.deinit(gpa);
    var forest = std.ArrayList(u32).empty;
    defer forest.deinit(gpa);
    const forest_mark = try gpa.alloc(bool, store.localCount());
    defer gpa.free(forest_mark);
    @memset(forest_mark, false);

    // A borrowed join parameter or several-lender call result anchors on
    // the solved lenders it reads through. It follows a payload that comes to
    // hold the unit of the value it is all of (`LendingPayloads`), and no other
    // held binding that splits into its own liveness group
    // (`adoptHeldBindings`); nor can a borrowed projection reading through such
    // a lender materialize as an alias of a representative that holds a unit.
    // Keep those borrowed bindings un-held while leaving owned containers free
    // to dismantle and release dead fields.
    var lending_payloads = try LendingPayloads.init(gpa, store, fact_ranges, .{
        .solution = solution,
        .is_param = is_param,
        .projected_root = projected_root,
        .projected_stmt = projected_stmt,
        .child_heads = borrow_child_heads,
        .child_edges = borrow_child_edges.items,
    });
    defer lending_payloads.deinit(gpa);
    const no_hold = try gpa.alloc(bool, store.localCount());
    defer gpa.free(no_hold);
    @memset(no_hold, false);
    var merge_lenders = solution.merge_lender.iterator(.{});
    while (merge_lenders.next()) |local_index| {
        const local: LIR.LocalId = @fromBackingInt(@intCast(local_index));
        if (!solution.isBorrowed(local)) continue;
        // A parameter gives up its fields only in the emissions that own it,
        // where it lends like any other owned container.
        if (is_param[local_index] and !solution.isJoinParam(local)) continue;
        if (try lending_payloads.lends(gpa, &dominance, local)) continue;
        no_hold[local_index] = true;
        try analysis.touchUnion(local);
        if (analysis.isView(local)) {
            analysis.viewCandidateOf(local).disqualified = true;
        } else if (analysis.state[local_index] != .transparent_alias and analysis.view_root.items[local_index] == .none) {
            analysis.disqualify(local);
        }
        if (analysis.projected_container[local_index].get()) |rep| {
            if (rep != local_index) {
                no_hold[rep] = true;
                const rep_local: LIR.LocalId = @fromBackingInt(rep);
                if (analysis.isView(rep_local)) {
                    analysis.viewCandidateOf(rep_local).disqualified = true;
                } else {
                    analysis.disqualify(rep_local);
                }
            }
        }
    }

    analysis.mentions = try analysis.mention_builder.buildReversed(gpa);
    analysis.mention_builder.deinit(gpa);

    var own_counts_it = analysis.candidates.valueIterator();
    while (own_counts_it.next()) |candidate| {
        candidate.own_read_count = @intCast(candidate.reads.items.len);
    }

    // Each component's read slots (design.md "Borrowed Read Slots") are
    // solved once its signatures are final, before any caller is solved, so a
    // call that borrows a container observes only what its callee reads.
    var read_summary = try arc_read_slots.Summary.init(gpa, store, layouts, rc_local, solution);
    defer read_summary.deinit(gpa);
    try read_summary.summarize(gpa, store, layouts, rc_local, solution);

    // Second phase: verify the surviving candidates' read shapes and spines,
    // and build the output.
    var result = Dismantles{
        .arena = base.SingleThreadArena.init(gpa),
        .takes = .init(gpa),
        .containers = .init(gpa),
        .owned_only_takes = .init(gpa),
        .owned_only_containers = .init(gpa),
        .owned_only_param_benefits = &.{},
        .take_bindings = &.{},
        .owned_only_binding_roots = .{},
        .field_restitution_args = .empty,
        .projection_units = .init(gpa),
        .complete_takes = .init(gpa),
        .projection_aliases = .init(gpa),
        .views = .init(gpa),
    };
    errdefer result.deinit();
    result.owned_only_param_benefits = try result.arena.allocator().alloc(arc_sig.ParamMask, store.procSpecCount());
    @memset(result.owned_only_param_benefits, 0);
    result.take_bindings = try result.arena.allocator().alloc(bool, store.localCount());
    @memset(result.take_bindings, false);
    result.owned_only_binding_roots = try SparseIndexColumn.init(gpa, store.localCount());

    var read_kinds = collections.DenseMap(LIR.CFStmtId, ReadKind).init(gpa);
    defer read_kinds.deinit();
    const proc_joins = try gpa.alloc(collections.DenseMap(u32, LIR.CFStmtId), store.procSpecCount());
    defer {
        for (proc_joins) |*joins| joins.deinit();
        gpa.free(proc_joins);
    }
    for (proc_joins) |*joins| joins.* = .init(gpa);
    const proc_join_param_bodies = try gpa.alloc(JoinParamBodies, store.procSpecCount());
    defer {
        for (proc_join_param_bodies) |*map| map.deinit(gpa);
        gpa.free(proc_join_param_bodies);
    }
    for (proc_join_param_bodies) |*map| map.* = .init(gpa);
    const joins_ready = try gpa.alloc(bool, store.procSpecCount());
    defer gpa.free(joins_ready);
    @memset(joins_ready, false);
    const proc_graphs = try gpa.alloc(FutureFields.ProcGraph, store.procSpecCount());
    defer gpa.free(proc_graphs);
    // The one successor of every statement the take flow walk passes straight
    // through, absent for a statement it must decode. Each candidate's walk
    // reads this column instead of loading every statement it passes.
    const straight_next = try gpa.alloc(OptionalU32, store.cfStmtCount());
    defer gpa.free(straight_next);
    for (straight_next, 0..) |*next, stmt_index| {
        next.* = switch (store.getCFStmtImmediate(@fromBackingInt(@intCast(stmt_index))).*) {
            inline .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .debug, .expect, .incref, .decref, .decref_if_initialized, .free, .dyn => |stmt| .some(@backingInt(stmt.next)),
            .set_local,
            .join,
            .switch_stmt,
            .jump,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .ret,
            .crash,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            => .none,
        };
    }

    var future_fields = FutureFields.init(gpa);
    defer future_fields.deinit(gpa);
    var body_states = collections.DenseMap(LIR.CFStmtId, FlowState).init(gpa);
    defer body_states.deinit();
    const FlowFrame = struct { cursor: LIR.CFStmtId, state: FlowState };
    var flow_frames = std.ArrayList(FlowFrame).empty;
    defer flow_frames.deinit(gpa);
    var field_restitutions = std.ArrayList(FieldRestitution).empty;
    defer field_restitutions.deinit(gpa);

    // A candidate's settled projection aliases add temporary edges to the
    // solved borrow graph. Remove them again if the SCC retracts its plan.
    var added_alias_parents = std.ArrayList(u32).empty;
    defer added_alias_parents.deinit(gpa);
    var forward_scratch = ForwardScratch{
        .forwards = .empty,
        .visited = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(gpa, store.cfStmtCount()),
        .stack = .empty,
        .successors = .empty,
        .joins = .{},
        .joins_proc = .none,
    };
    defer forward_scratch.deinit(gpa);
    var operand_sites = std.ArrayList(OperandSite).empty;
    defer operand_sites.deinit(gpa);
    var alias_observers = std.ArrayList(u32).empty;
    defer alias_observers.deinit(gpa);
    var queued_observers = std.AutoHashMapUnmanaged(u32, void).empty;
    defer queued_observers.deinit(gpa);
    var move_sites = std.ArrayList(SolvedMoveSite).empty;
    defer move_sites.deinit(gpa);
    var death_sites = std.ArrayList(FieldDeathSite).empty;
    defer death_sites.deinit(gpa);
    var keeping_reads = std.ArrayList(LIR.CFStmtId).empty;
    defer keeping_reads.deinit(gpa);
    // Per read of the container being solved: whether it defines a view whose
    // borrow forest has a consuming operand (see `operandSiteUse`).
    var view_demand = std.ArrayList(bool).empty;
    defer view_demand.deinit(gpa);
    var rc_slots = std.ArrayList(layout_mod.Store.RcSlot).empty;
    defer rc_slots.deinit(gpa);
    var bounds = std.ArrayList(u32).empty;
    defer bounds.deinit(gpa);
    // The bindings that name the value of the read being cut: its target and
    // the pure aliases of it.
    var named = std.ArrayList(LIR.LocalId).empty;
    defer named.deinit(gpa);
    // What each whole use of the current candidate reads (`wholeUseReads`).
    var whole_use_reads = std.ArrayList(?u64).empty;
    defer whole_use_reads.deinit(gpa);
    var pieces = std.ArrayList(SlotRange).empty;
    defer pieces.deinit(gpa);
    var read_masks = std.ArrayList(u64).empty;
    defer read_masks.deinit(gpa);
    // The containers of one component's solve: its candidates, then each view
    // whose definition took its slots, solved right after its container.
    const SolveEntry = struct {
        local: u32,
        view: bool,
        /// A payload view queued by the committed take of the tag-union view
        /// it dismantles.
        held_union_payload: bool = false,
    };
    var solve_queue = std.ArrayList(SolveEntry).empty;
    defer solve_queue.deinit(gpa);
    // Per container: reads solved as owned-demanded takes whose binding is
    // borrowed, and those that turned out not to be takes. A borrowed binding
    // that holds no unit reads the container's slots at every later mention.
    var deferred_takes = std.ArrayList(u32).empty;
    defer deferred_takes.deinit(gpa);
    var declined_takes = std.AutoHashMapUnmanaged(u32, void).empty;
    defer declined_takes.deinit(gpa);
    // The reads of the container being solved whose call's receipt was
    // declined because the read is no take (see `FieldRestitution`), keyed by
    // the read's statement.
    var declined_receipts = collections.DenseMap(LIR.CFStmtId, void).init(gpa);
    defer declined_receipts.deinit();
    var held_views = std.AutoHashMapUnmanaged(u32, void).empty;
    defer held_views.deinit(gpa);
    // Per read of the container being solved: the earlier read of the same
    // slots it is solved as an alias of, if any (see `rereadCandidate`), and
    // the reads that turned out not to hold the take their rereads assumed.
    var reread_rep = std.ArrayList(OptionalU32).empty;
    defer reread_rep.deinit(gpa);
    var is_reread_rep = std.ArrayList(bool).empty;
    defer is_reread_rep.deinit(gpa);
    // The container's rereadable reads ordered by slots, layout and dominator
    // tree preorder, so one stack walk finds every read's representative.
    var reread_sites = std.ArrayList(RereadSite).empty;
    defer reread_sites.deinit(gpa);
    var reread_stack = std.ArrayList(RereadSite).empty;
    defer reread_stack.deinit(gpa);
    var declined_reps = std.AutoHashMapUnmanaged(u32, void).empty;
    defer declined_reps.deinit(gpa);
    // Committed rereads, keyed by the reread's statement, materialized as
    // aliases of their representatives once every component is solved.
    var reread_aliases = std.AutoArrayHashMapUnmanaged(u32, RereadAlias).empty;
    defer reread_aliases.deinit(gpa);
    // The leaders of liveness groups holding a borrow anchored on several
    // lenders, which no borrowed reread may leave (see `rereadCandidate`).
    var multi_anchor_groups: std.bit_set.DynamicBitSetUnmanaged = .{};
    defer multi_anchor_groups.deinit(gpa);
    if (solution.extra_anchors.count() != 0) {
        multi_anchor_groups = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(gpa, store.localCount());
        var anchored = solution.extra_anchors.keyIterator();
        while (anchored.next()) |local_index| {
            multi_anchor_groups.set(@backingInt(solution.leaderOf(@fromBackingInt(local_index.*))));
        }
    }

    // A projected container's commit marks the reads on its access path, and
    // a deferred read is settled by the candidate its source resolves to: the
    // container's root or any candidate between the root and the container.
    // Each projected container is therefore solved before the nearest
    // candidate above it on its access path, which in turn is solved before
    // the next one above it, up to the root.
    const below_head = try gpa.alloc(OptionalU32, store.localCount());
    defer gpa.free(below_head);
    @memset(below_head, .none);
    const below_next = try gpa.alloc(OptionalU32, store.localCount());
    defer gpa.free(below_next);
    @memset(below_next, .none);
    // The nearest candidate above each access-path read, filled as walks
    // pass it, so every read is walked through once.
    const candidate_above = try gpa.alloc(CandidateAbove, store.localCount());
    defer gpa.free(candidate_above);
    @memset(candidate_above, .unknown);
    var above_walk = std.ArrayList(u32).empty;
    defer above_walk.deinit(gpa);
    var below_it = analysis.candidates.keyIterator();
    while (below_it.next()) |key| {
        const container = key.*;
        const root = projected_root[container].get() orelse continue;
        above_walk.clearRetainingCapacity();
        var cursor = path_source[container];
        const above: ?u32 = while (cursor.get()) |read| {
            // An owned canonicalized read keeps its own unit, so only
            // borrowed canonicalized reads resolve through their representative.
            const node = if (solution.isBorrowed(@fromBackingInt(read)))
                (projected_container[read].get() orelse read)
            else
                read;
            if (analysis.candidates.contains(node)) break node;
            if (node == root) break null;
            if (candidate_above[node] != .unknown) break candidate_above[node].candidate();
            try above_walk.append(gpa, node);
            cursor = path_source[node];
        } else null;
        for (above_walk.items) |node| candidate_above[node] = .of(above);
        const above_index = above orelse continue;
        below_next[container] = below_head[above_index];
        below_head[above_index] = .some(container);
    }

    // A root's deferred reads are settled by their representatives' plans,
    // and a representative's layout is a proper part of its root's layout,
    // so the dependency graph is acyclic. Solve representatives before roots,
    // and projected containers before the candidates above them.
    var candidate_order = std.ArrayList(u32).empty;
    defer candidate_order.deinit(gpa);
    try candidate_order.ensureTotalCapacity(gpa, analysis.candidates.count());
    const order_marks = try gpa.alloc(OrderMark, store.localCount());
    defer gpa.free(order_marks);
    @memset(order_marks, .unvisited);
    var order_stack = std.ArrayList(u32).empty;
    defer order_stack.deinit(gpa);
    var order_it = analysis.candidates.keyIterator();
    while (order_it.next()) |key| {
        if (order_marks[key.*] != .unvisited) continue;
        try order_stack.append(gpa, key.*);
        while (order_stack.items.len != 0) {
            const index = order_stack.items[order_stack.items.len - 1];
            switch (order_marks[index]) {
                .unvisited => {
                    order_marks[index] = .visiting;
                    var next_below = below_head[index].get();
                    while (next_below) |below| : (next_below = below_next[below].get()) {
                        switch (order_marks[below]) {
                            .unvisited => try order_stack.append(gpa, below),
                            .visiting => dismantleInvariant("ARC dismantle projected container formed a cycle with a candidate above it"),
                            .ordered => {},
                        }
                    }
                    for (analysis.candidates.getPtr(index).?.equivalenced_reads.items) |deferred| {
                        const representative_index = @backingInt(deferred.representative);
                        switch (order_marks[representative_index]) {
                            .unvisited => if (analysis.candidates.contains(representative_index)) {
                                try order_stack.append(gpa, representative_index);
                            },
                            .visiting => dismantleInvariant("ARC dismantle projection representatives formed a cycle"),
                            .ordered => {},
                        }
                    }
                    if (projected_container[index].get()) |rep_index| {
                        if (rep_index != index) switch (order_marks[rep_index]) {
                            .unvisited => if (analysis.candidates.contains(rep_index)) {
                                try order_stack.append(gpa, rep_index);
                            },
                            .visiting => dismantleInvariant("ARC dismantle projection representative formed a cycle"),
                            .ordered => {},
                        };
                    }
                },
                .visiting => {
                    order_marks[index] = .ordered;
                    candidate_order.appendAssumeCapacity(index);
                    _ = order_stack.pop();
                },
                .ordered => _ = order_stack.pop(),
            }
        }
    }

    // A borrowed parameter whose owned variant takes a field is a mandatory
    // variant for every caller passing it a dying value, so a call argument
    // at such a position is an owned operand exactly like one at an owned
    // position. Its demand must be known before the caller's takes are
    // solved, so candidates are solved one call-graph component at a time,
    // callees first, and each component publishes its parameter benefits
    // before any caller is solved. Procedures sharing statements form one
    // graph node, because their shared statements have one owner here.
    const proc_count = store.procSpecCount();
    var scc_arena = std.heap.ArenaAllocator.init(gpa);
    defer scc_arena.deinit();
    const scc_allocator = scc_arena.allocator();
    const group_of_proc = try scc_allocator.alloc(u32, proc_count);
    for (group_of_proc, 0..) |*group, proc_index| group.* = dominance.root(@intCast(proc_index));
    var call_stmts = std.ArrayList(u32).empty;
    for (fact_ranges) |range| {
        for (range.calls.items) |call_stmt| try call_stmts.append(scc_allocator, @backingInt(call_stmt));
    }
    const succ_starts = try scc_allocator.alloc(u32, proc_count + 1);
    @memset(succ_starts, 0);
    for (call_stmts.items) |call_index| succ_starts[group_of_proc[stmt_proc[call_index].get().?] + 1] += 1;
    for (1..proc_count + 1) |index| succ_starts[index] += succ_starts[index - 1];
    const succs = try scc_allocator.alloc(u32, call_stmts.items.len);
    const succ_fill = try scc_allocator.dupe(u32, succ_starts[0..proc_count]);
    for (call_stmts.items) |call_index| {
        const caller = group_of_proc[stmt_proc[call_index].get().?];
        const callee = store.getCFStmtImmediate(@fromBackingInt(call_index)).assign_call.proc;
        succs[succ_fill[caller]] = group_of_proc[@backingInt(callee)];
        succ_fill[caller] += 1;
    }
    const preds = try collections.csr.transpose(scc_allocator, succ_starts, succs);
    const components = try collections.scc.compute(scc_allocator, succ_starts, succs, preds.starts, preds.targets);
    const component_count = components.count();
    const component_of_proc = try scc_allocator.alloc(u32, proc_count);
    for (component_of_proc, group_of_proc) |*component, group| component.* = components.component_of[group];

    var candidate_keys = std.ArrayList(u32).empty;
    var candidate_values = std.ArrayList(u32).empty;
    for (candidate_order.items) |candidate_index| {
        const stmt = candidateStatement(analysis.candidates.getPtr(candidate_index).?) orelse continue;
        try candidate_keys.append(scc_allocator, component_of_proc[stmt_proc[@backingInt(stmt)].get().?]);
        try candidate_values.append(scc_allocator, candidate_index);
    }
    for (candidate_order.items) |candidate_index| {
        const candidate = analysis.candidates.getPtr(candidate_index).?;
        const stmt = candidateStatement(candidate) orelse continue;
        for (candidate.equivalenced_reads.items) |deferred| {
            const representative = analysis.candidates.getPtr(@backingInt(deferred.representative)) orelse continue;
            const representative_stmt = candidateStatement(representative) orelse continue;
            if (component_of_proc[stmt_proc[@backingInt(representative_stmt)].get().?] != component_of_proc[stmt_proc[@backingInt(stmt)].get().?]) {
                dismantleInvariant("ARC dismantle projection representative left its root's call-graph component");
            }
        }
    }
    const candidate_buckets = try ComponentBuckets.build(scc_allocator, component_count, candidate_keys.items, candidate_values.items);
    const call_keys = try scc_allocator.alloc(u32, call_stmts.items.len);
    for (call_keys, call_stmts.items) |*key, call_index| key.* = component_of_proc[stmt_proc[call_index].get().?];
    const call_buckets = try ComponentBuckets.build(scc_allocator, component_count, call_keys, call_stmts.items);
    var all_place_reads = std.ArrayList(PlaceRead).empty;
    for (fact_ranges) |range| try all_place_reads.appendSlice(scc_allocator, range.place_reads.items);
    const place_read_keys = try scc_allocator.alloc(u32, all_place_reads.items.len);
    const place_read_values = try scc_allocator.alloc(u32, all_place_reads.items.len);
    for (all_place_reads.items, place_read_keys, place_read_values, 0..) |read, *key, *value, index| {
        key.* = component_of_proc[stmt_proc[read.stmt].get().?];
        value.* = @intCast(index);
    }
    const place_read_buckets = try ComponentBuckets.build(scc_allocator, component_count, place_read_keys, place_read_values);
    // Every parameter benefit published so far, which classifies operands.
    const operand_benefits = try scc_allocator.alloc(arc_sig.ParamMask, proc_count);
    @memset(operand_benefits, 0);
    // Parameters whose entire unit moves on every returning path. These
    // are working facts of the current component, not another call ABI.
    const component_totals = try scc_allocator.alloc(arc_sig.ParamMask, proc_count);
    @memset(component_totals, 0);
    const proc_values = try scc_allocator.alloc(u32, proc_count);
    for (proc_values, 0..) |*value, index| value.* = @intCast(index);
    const proc_buckets = try ComponentBuckets.build(scc_allocator, component_count, component_of_proc, proc_values);

    // The procedure a parameter belongs to and its position, `ambiguous`
    // when it is a parameter of several procedures.
    var arriving = std.ArrayList(CarriedParam).empty;
    defer arriving.deinit(gpa);
    var param_info = std.AutoHashMapUnmanaged(u32, ParamInfo).empty;
    defer param_info.deinit(gpa);
    for (0..proc_count) |proc_index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(proc_index))));
        const params = store.getLocalSpan(store.getProcSpecImmediate(proc_id).args);
        for (0..GuardedList.borrowLen(params)) |position| {
            const param = GuardedList.at(params, position);
            const param_index = @backingInt(param);
            if (position >= arc_sig.tracked_param_count) continue;
            const param_slot = try param_info.getOrPut(gpa, param_index);
            if (param_slot.found_existing) {
                param_slot.value_ptr.* = .{ .proc = 0, .position = 0, .ambiguous = true };
                continue;
            }
            param_slot.value_ptr.* = .{ .proc = @intCast(proc_index), .position = @intCast(position) };
        }
    }

    // Every committed write of the component being solved, so a recursive
    // component whose own benefits add demand can retract and solve again.
    var undo = std.ArrayList(UndoEntry).empty;
    defer undo.deinit(gpa);
    var benefit_ranges = std.ArrayList(SlotRange).empty;
    defer benefit_ranges.deinit(gpa);
    // By parameter benefit key: the slots of the parameter's layout whose
    // unit an emission owning the parameter takes, directly or by a whole
    // move or a last-use forward to a callee that takes it. A caller whose
    // whole move gives such a slot up leaves the callee the only unit to
    // take.
    var param_benefit_slots = std.AutoHashMapUnmanaged(u32, []const SlotRange).empty;
    defer param_benefit_slots.deinit(gpa);

    // `root` is the place's unit-carrying origin, which parameter benefits
    // trace through every link. `owner` is the nearest binding on the
    // place's chain that holds a unit of its own: the root, or a take
    // binding or owned-only binding between the root and this local, which
    // holds the field unit its take consumed. `projected` is relative to
    // `owner`.
    // The ownership place a local's unit comes from. `root` is absent when
    // the local is reached from several roots; `owner` is absent when it is
    // reached from several owners of one root.
    const PlaceEdge = struct {
        source: u32,
        target: u32,
        kind: PlaceEdgeKind,
    };
    var places = std.AutoHashMapUnmanaged(u32, PlaceOrigin).empty;
    defer places.deinit(gpa);
    var component_place_keys = std.ArrayList(u32).empty;
    defer component_place_keys.deinit(gpa);
    var held_payloads: std.AutoHashMapUnmanaged(u32, void) = .empty;
    defer held_payloads.deinit(gpa);
    var place_edges: collections.SortedGroups(PlaceEdge) = .{};
    defer place_edges.deinit(gpa);
    var place_work = std.ArrayList(u32).empty;
    defer place_work.deinit(gpa);
    // A direct call passing a parameter's place to a callee position:
    // `source` is the parameter's benefit key, `root` the parameter, and
    // `whole` whether the argument is the parameter's own value rather than
    // a projection of it.
    const BenefitEdge = struct {
        source: u32,
        root: u32,
        call: LIR.CFStmtId,
        position: u8,
        whole: bool,
    };
    var benefit_edges: collections.SortedGroups(BenefitEdge) = .{};
    var edge_last_uses = std.AutoHashMapUnmanaged(CallArg, bool).empty;
    defer edge_last_uses.deinit(gpa);
    defer benefit_edges.deinit(gpa);
    var benefit_work = std.ArrayList(u32).empty;
    defer benefit_work.deinit(gpa);

    var component = component_count;
    while (component > 0) {
        component -= 1;
        const scc_candidates = candidate_buckets.of(component);
        const scc_calls = call_buckets.of(component);
        const scc_place_reads = place_read_buckets.of(component);
        const scc_procs = proc_buckets.of(component);
        var recursive = false;
        for (scc_calls) |call_index| {
            const callee = store.getCFStmtImmediate(@fromBackingInt(call_index)).assign_call.proc;
            if (component_of_proc[@backingInt(callee)] == component) recursive = true;
        }
        undo.clearRetainingCapacity();
        var solved = false;
        while (true) {
            // A refcounted argument at a borrowed position whose owned
            // variant takes a field is a consuming operand, like one at an
            // owned position. A benefit once seen keeps classifying its
            // positions, so the operands only grow: a recursive component
            // whose own new benefits add one solves again.
            var operands_changed = false;
            for (scc_calls) |call_index| {
                const call = store.getCFStmtImmediate(@fromBackingInt(call_index)).assign_call;
                if (solution.isPinnedProc(call.proc)) continue;
                const added = result.owned_only_param_benefits[@backingInt(call.proc)] & ~operand_benefits[@backingInt(call.proc)];
                if (added == 0) continue;
                const callee_sig = solution.sigOf(call.proc);
                const args = store.getLocalSpan(call.args);
                for (0..@min(GuardedList.borrowLen(args), arc_sig.tracked_param_count)) |position| {
                    const bit = arc_sig.paramBit(position).?;
                    if ((added & bit) == 0 or callee_sig.paramMode(position) != .borrowed) continue;
                    if (rc_local[@backingInt(GuardedList.at(args, position))]) operands_changed = true;
                }
            }
            for (scc_calls) |call_index| {
                const callee_index = @backingInt(store.getCFStmtImmediate(@fromBackingInt(call_index)).assign_call.proc);
                operand_benefits[callee_index] |= result.owned_only_param_benefits[callee_index];
            }
            if (solved) {
                // The component's own benefits added no operand: its last
                // solve is final.
                if (!operands_changed) break;
                var undo_index = undo.items.len;
                while (undo_index > 0) {
                    undo_index -= 1;
                    switch (undo.items[undo_index]) {
                        .take => |stmt| _ = result.takes.remove(stmt),
                        .owned_only_take => |stmt| _ = result.owned_only_takes.remove(stmt),
                        .complete_take => |stmt| _ = result.complete_takes.remove(stmt),
                        .take_binding => |local| result.take_bindings[@backingInt(local)] = false,
                        .binding_root => |local| result.owned_only_binding_roots.items[@backingInt(local)] = .none,
                        .restitution => |call_arg| _ = result.field_restitution_args.remove(call_arg),
                        .operand_take => |call_arg| _ = result.operand_takes.remove(call_arg),
                        .owned_only_operand_take => |call_arg| _ = result.owned_only_operand_takes.remove(call_arg),
                        .move_site => |call_arg| _ = result.move_sites.remove(call_arg),
                        .field_death => |point| _ = result.field_deaths.remove(point),
                        .container => |local| _ = result.containers.remove(local),
                        .owned_only_container => |local| _ = result.owned_only_containers.remove(local),
                        .union_container => |entry| {
                            const containers = if (entry.owned_only) &result.owned_only_containers else &result.containers;
                            if (entry.prior) |prior| try containers.put(entry.union_local, prior) else _ = containers.remove(entry.union_local);
                        },
                        .benefit_slots => |entry| if (entry.previous) |previous| {
                            (param_benefit_slots.getPtr(entry.key) orelse dismantleInvariant("ARC dismantle lost a parameter's benefit slots")).* = previous;
                        } else {
                            _ = param_benefit_slots.remove(entry.key);
                        },
                        .path_take => |local| path_takes.unmark(local),
                        .reread_alias => |stmt| _ = reread_aliases.swapRemove(stmt),
                    }
                }
                undo.clearRetainingCapacity();
                path_takes.retractSettlements();
                for (component_place_keys.items) |key| _ = places.remove(key);
                for (scc_procs) |proc_index| {
                    result.owned_only_param_benefits[proc_index] = 0;
                    component_totals[proc_index] = 0;
                }
            }
            solved = true;

            solve_queue.clearRetainingCapacity();
            for (scc_candidates) |candidate_index| try solve_queue.append(gpa, .{ .local = candidate_index, .view = false });
            var queue_index: usize = 0;
            candidates: while (queue_index < solve_queue.items.len) : (queue_index += 1) {
                const entry = solve_queue.items[queue_index];
                const candidate_index = entry.local;
                const local: LIR.LocalId = @fromBackingInt(@intCast(candidate_index));
                const candidate = if (entry.view) analysis.view_candidates.getPtr(candidate_index).? else analysis.candidates.getPtr(candidate_index).?;
                if (candidate.disqualified) continue;
                // Every read of a view's container went through the view, so only
                // views nested inside it can hold a read's slots.
                const reads_stop: OptionalU32 = if (entry.view) .some(candidate_index) else .none;
                defer {
                    while (added_alias_parents.pop()) |parent| {
                        const edge = borrow_child_edges.pop().?;
                        _ = analysis.materialized_lenders.remove(edge.local);
                        borrow_child_heads[parent] = edge.next;
                    }
                }
                if (!entry.view) {
                    // A deferred read whose representative holds a committed take is
                    // that representative's alias; every other one is an ordinary
                    // field read of this container.
                    candidate.reads.shrinkRetainingCapacity(candidate.own_read_count);
                    for (candidate.equivalenced_reads.items) |deferred| {
                        if (representativeHoldsTake(store, layouts, &analysis, &result, &path_takes, deferred.representative)) {
                            if (solution.isBorrowed(deferred.read.target)) {
                                const parent = @backingInt(deferred.representative);
                                if (solution.borrowSourceOf(deferred.read.target) == deferred.representative) continue;
                                try added_alias_parents.ensureUnusedCapacity(gpa, 1);
                                try analysis.materialized_lenders.putNoClobber(gpa, @backingInt(deferred.read.target), parent);
                                try borrow_child_edges.append(gpa, .{ .local = @backingInt(deferred.read.target), .next = borrow_child_heads[parent] });
                                added_alias_parents.appendAssumeCapacity(parent);
                                borrow_child_heads[parent] = .some(@intCast(borrow_child_edges.items.len - 1));
                            }
                            continue;
                        }
                        path_takes.settleUnheld(deferred.representative);
                        try candidate.reads.append(gpa, deferred.read);
                    }
                }
                // A container no field of which is read by name can still give
                // some of them up where it moves whole, while a later whole
                // use reads the others.
                const first_use = if (candidate.reads.items.len != 0)
                    candidate.reads.items[0].stmt
                else if (candidate.whole_uses.items.len >= 2)
                    candidate.whole_uses.items[0]
                else
                    continue;
                if (candidate.reads.items.len == 0) {
                    // Only a record has fields to give up beside others.
                    if (ProductFields.of(store, layouts, local) == null) continue;
                    const moves = for (candidate.whole_uses.items) |stmt| {
                        if (wholeMoveSite(store, solution, &analysis, operand_benefits, local, entry.view, stmt) != null) break true;
                    } else false;
                    if (!moves) continue;
                }

                // An owned canonicalized read whose representative holds a take
                // is materialized as an owned same-value alias of that
                // representative, not a projection of its source root.
                const materialized_as_alias = if (projected_container[candidate_index].get()) |rep_index|
                    rep_index != candidate_index and representativeHoldsTake(store, layouts, &analysis, &result, &path_takes, @fromBackingInt(rep_index))
                else
                    false;

                // A payload view dismantles its tag union: the view holds no unit of
                // its own, but an ownership-complete view of a root that dies whole,
                // is bound once (a parameter never redefined in the body, or a local
                // defined once), and is otherwise only aliased or discriminated
                // spends the root's unit through its fields.
                const union_root: ?*UnionRoot = if (entry.view) null else if (analysis.view_root.items[@backingInt(local)].get()) |view_root| blk: {
                    const root_entry = analysis.union_roots.getPtr(view_root) orelse continue :candidates;
                    if (analysis.state[view_root] == .view) {
                        // The union is a view: it holds a unit to spend only
                        // once its container commits its take, which queues
                        // this payload view.
                        if (!entry.held_union_payload) continue :candidates;
                        root_entry.def_count = 1;
                        root_entry.def_stmt = analysis.view_candidates.getPtr(view_root).?.def_stmt;
                    }
                    const single_binding = if (analysis.is_param[view_root])
                        root_entry.def_count == 0
                    else
                        root_entry.def_count == 1;
                    if (root_entry.disqualified or !single_binding) continue :candidates;
                    break :blk root_entry;
                } else null;

                // An ownership-complete projected struct can receive its root's exact
                // unit in an owned emission, and an owned same-value binding holds the
                // unit its definition gave it. A borrowed reference-defined container
                // holds no unit of its own to dismantle.
                const spine_start: LIR.CFStmtId = if (candidate.join_starts.items.len != 0)
                    candidate.join_starts.items[0]
                else if (candidate.def_count == 1)
                    switch (store.getCFStmtImmediate(candidate.def_stmt.get().?).*) {
                        inline .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag => |stmt| stmt.next,
                        .assign_ref => |stmt| if (entry.view or
                            union_root != null or
                            analysis.projected_root[@backingInt(local)] != .none or
                            !solution.isBorrowed(local)) stmt.next else continue :candidates,
                        .set_local => continue :candidates,
                        .dyn => |stmt| if (solution.isBorrowed(local)) continue :candidates else stmt.next,
                        .init_uninitialized,
                        .store_struct,
                        .store_tag,
                        .debug,
                        .expect,
                        .expect_err,
                        .runtime_error,
                        .comptime_exhaustiveness_failed,
                        .incref,
                        .decref,
                        .decref_if_initialized,
                        .free,
                        .switch_stmt,
                        .switch_initialized_payload,
                        .str_match,
                        .str_match_set,
                        .join,
                        .jump,
                        .ret,
                        .crash,
                        => continue :candidates,
                    }
                else if (candidate.def_count == 0)
                    ((param_bodies.get(local) orelse continue :candidates).get() orelse continue :candidates)
                else
                    continue :candidates;

                // Only refcounted fields carry stored units worth taking; a
                // container with no refcounted take keeps its ordinary whole
                // release.
                const local_layout_idx = store.getLocal(local).layout_idx;
                rc_slots.clearRetainingCapacity();
                const fields = ProductFields.of(store, layouts, local).?;
                try fields.appendRcSlots(gpa, &rc_slots);
                // Cut the slots at every read's bounds, and keep the pieces
                // holding stored units: one mask bit each.
                bounds.clearRetainingCapacity();
                try bounds.append(gpa, 0);
                try bounds.append(gpa, fields.slotCount());
                for (candidate.reads.items) |read| {
                    try bounds.append(gpa, read.slots.first);
                    try bounds.append(gpa, read.slots.end());
                }
                whole_use_reads.clearRetainingCapacity();
                if (!entry.view and union_root == null) {
                    const reader = stmt_proc[@backingInt(first_use)].get() orelse continue;
                    for (candidate.whole_uses.items) |stmt| {
                        const reads = wholeUseReads(store, layouts, solution, &read_summary, &analysis, @fromBackingInt(@intCast(reader)), local, stmt);
                        try whole_use_reads.append(gpa, reads);
                        try appendRunBounds(gpa, reads orelse continue, &bounds);
                    }
                }
                for (candidate.reads.items) |read| {
                    if (!solution.isBorrowed(read.target) or arc_read_slots.trackedSlotCount(store, layouts, read.target) == null) continue;
                    const reader = stmt_proc[@backingInt(read.stmt)].get() orelse continue;
                    named.clearRetainingCapacity();
                    try named.append(gpa, read.target);
                    var next_named: usize = 0;
                    while (next_named < named.items.len) : (next_named += 1) {
                        for (analysis.mentions.group(@backingInt(named.items[next_named]))) |mention| {
                            const stmt = store.getCFStmtImmediate(@fromBackingInt(mention));
                            if (stmt.* == .assign_ref and stmt.assign_ref.op.source == named.items[next_named] and solution.namesValueOf(stmt.assign_ref.target, named.items[next_named])) {
                                try named.append(gpa, stmt.assign_ref.target);
                            }
                            const slots = partUseReads(store, layouts, solution, &read_summary, @fromBackingInt(@intCast(reader)), read, @fromBackingInt(mention)) orelse continue;
                            const first_bound = bounds.items.len;
                            try appendRunBounds(gpa, slots, &bounds);
                            for (bounds.items[first_bound..]) |*bound| bound.* += read.slots.first;
                        }
                    }
                }
                std.sort.pdq(u32, bounds.items, {}, std.sort.asc(u32));
                pieces.clearRetainingCapacity();
                var next_rc: usize = 0;
                for (bounds.items[0 .. bounds.items.len - 1], bounds.items[1..]) |low, high| {
                    if (low == high) continue;
                    while (next_rc < rc_slots.items.len and rc_slots.items[next_rc].slot < low) next_rc += 1;
                    if (next_rc == rc_slots.items.len or rc_slots.items[next_rc].slot >= high) continue;
                    try pieces.append(gpa, .{ .first = low, .count = high - low });
                }
                if (pieces.items.len > 64) continue :candidates;
                const rc_mask: u64 = if (pieces.items.len == 64) ~@as(u64, 0) else (@as(u64, 1) << @intCast(pieces.items.len)) - 1;
                read_masks.clearRetainingCapacity();
                for (candidate.reads.items) |read| {
                    var mask: u64 = 0;
                    for (pieces.items, 0..) |piece, index| {
                        if (piece.first >= read.slots.first and piece.end() <= read.slots.end()) mask |= @as(u64, 1) << @intCast(index);
                    }
                    try read_masks.append(gpa, mask);
                }

                const owner = stmt_proc[@backingInt(first_use)].get() orelse continue;
                if (shared_stmts.isSet(@backingInt(first_use))) continue;
                if (!joins_ready[owner]) {
                    joins_ready[owner] = true;
                    try collectProcJoinBodies(gpa, store, solution.procStatements(@fromBackingInt(@intCast(owner))), &proc_joins[owner], &proc_join_param_bodies[owner]);
                    const proc_body = store.getProcSpecImmediate(@fromBackingInt(@intCast(owner))).body.get().?;
                    proc_graphs[owner] = try future_fields.buildProcGraph(gpa, store, &.{proc_body}, &proc_joins[owner]);
                }
                const join_bodies = &proc_joins[owner];

                // Verify each field by a forward dataflow from the container's
                // definition over the control-flow graph: a consuming read is a take
                // only if the field cannot have been taken yet at that point, a
                // borrow of a taken field must run before every take that could
                // reach it. Divergent residuals remain exact per path in ARC. Loops
                // poison themselves unless an explicit reinitialization or outcome
                // receipt supplies the field again before the next take.
                // A view whose borrow forest has a consuming operand carries its
                // whole range there, so it is solved as the take of that range at
                // its definition. So is a read of a boxable field, whose
                // recursion box only a take at the read releases. Every other
                // read solved borrowed holds no unit and takes, if at all, at
                // its consuming operands.
                view_demand.clearRetainingCapacity();
                const held_union: ?u32 = if (entry.held_union_payload)
                    analysis.view_root.items[candidate_index].get() orelse dismantleInvariant("ARC dismantle queued a payload with no union view")
                else
                    null;
                const container_owned_only = if (entry.view)
                    !result.take_bindings[candidate_index]
                else if (held_union) |view|
                    !result.take_bindings[view]
                else
                    union_root == null and solution.isBorrowed(local) and solution.isBorrowed(if (analysis.projected_root[@backingInt(local)].get()) |root|
                        @as(LIR.LocalId, @fromBackingInt(root))
                    else
                        local);
                const part_calls: PartCalls = .{
                    .store = store,
                    .layouts = layouts,
                    .solution = solution,
                    .read_summary = &read_summary,
                    .owner = @fromBackingInt(@intCast(owner)),
                    .pieces = pieces.items,
                    .in_union = union_root != null,
                };
                for (candidate.reads.items, read_masks.items) |read, bit| {
                    var demanded = false;
                    // An owned emission of a procedure whose parameter
                    // lends its borrowed return owns that return, so a
                    // field the return carries leaves the parameter there.
                    if (!no_hold[@backingInt(read.target)] and container_owned_only and solution.isBorrowed(read.target) and solution.sigOf(@fromBackingInt(@intCast(owner))).ret_mode == .borrowed) {
                        try collectBorrowForest(gpa, store, &analysis, borrow_child_heads, borrow_child_edges.items, &borrow_stack, &forest, forest_mark, @backingInt(read.target));
                        demanded = forestReturns(store, solution, &analysis, forest.items, forest_mark, @backingInt(read.target));
                        for (forest.items) |borrower| forest_mark[borrower] = false;
                    }
                    // A boxed payload can hold the unit of a field it is read
                    // out of only where that field's binding does, so a
                    // consumer reached past one demands the field too.
                    const chain: ?ValueChain = if (no_hold[@backingInt(read.target)] or demanded or !solution.isBorrowed(read.target))
                        null
                    else if (read.view or read.boxable)
                        .through_boxes
                    else if (boxed_payloads.count() != 0 and layouts.getLayout(store.getLocal(read.target).layout_idx).tag == .dynamic)
                        .past_a_box
                    else
                        null;
                    if (chain) |followed| {
                        try collectBorrowForest(gpa, store, &analysis, borrow_child_heads, borrow_child_edges.items, &borrow_stack, &forest, forest_mark, @backingInt(read.target));
                        demanded = forestHasOperandSite(store, solution, @fromBackingInt(@intCast(owner)), &analysis, operand_benefits, rc_local, forest.items, forest_mark, @backingInt(read.target), followed, .{ .calls = &part_calls, .read = read, .bit = bit });
                        for (forest.items) |borrower| forest_mark[borrower] = false;
                    }
                    // A tag-union view that dismantles through a payload view
                    // is held so that view's reads can take its fields, in the
                    // emissions this container's takes apply to.
                    if (!no_hold[@backingInt(read.target)] and !demanded and read.view and solution.isBorrowed(read.target)) {
                        demanded = for (analysis.heldUnionReads(@backingInt(read.target))) |payload| {
                            if (analysis.dismantlesHeldUnion(payload)) break true;
                        } else false;
                    }
                    try view_demand.append(gpa, demanded);
                }
                declined_takes.clearRetainingCapacity();
                declined_receipts.clearRetainingCapacity();
                declined_reps.clearRetainingCapacity();
                reread_sites.clearRetainingCapacity();
                const order: RereadOrder = .{ .store = store, .reads = candidate.reads.items };
                if (!entry.view and union_root == null) {
                    for (candidate.reads.items, read_masks.items, view_demand.items, 0..) |read, bit, demanded, read_index| {
                        if (!rereadCandidate(store, layouts, solution, &multi_anchor_groups, read, bit, demanded, false)) continue;
                        try reread_sites.append(gpa, .{ .read_index = @intCast(read_index), .interval = .{ .component = 0, .enter = 0, .leave = 0 } });
                    }
                    std.sort.pdq(RereadSite, reread_sites.items, order, RereadOrder.lessThan);
                    // Only a group of two or more reads, one of which can stand
                    // for the others, can hold a reread; only its reads need
                    // their places in the dominator tree.
                    var kept: usize = 0;
                    var group_start: usize = 0;
                    while (group_start < reread_sites.items.len) {
                        var group_end = group_start + 1;
                        while (group_end < reread_sites.items.len and order.sameGroup(reread_sites.items[group_start], reread_sites.items[group_end])) group_end += 1;
                        var has_representative = false;
                        for (reread_sites.items[group_start..group_end]) |site| {
                            const index = site.read_index;
                            has_representative = has_representative or rereadCandidate(store, layouts, solution, &multi_anchor_groups, candidate.reads.items[index], read_masks.items[index], view_demand.items[index], true);
                        }
                        if (group_end - group_start >= 2 and has_representative) {
                            for (reread_sites.items[group_start..group_end]) |site| {
                                const interval = (try dominance.interval(gpa, candidate.reads.items[site.read_index].stmt)) orelse continue;
                                reread_sites.items[kept] = .{ .read_index = site.read_index, .interval = interval };
                                kept += 1;
                            }
                        }
                        group_start = group_end;
                    }
                    reread_sites.shrinkRetainingCapacity(kept);
                    std.sort.pdq(RereadSite, reread_sites.items, order, RereadOrder.lessThan);
                }
                // An owned call position or owned same-value binding that
                // receives the container whole while it is read again
                // afterwards leaves the container holding a unit of every
                // field. The fields nothing observes afterwards are dead in
                // that unit there, so the container can release them at
                // once and the receiver then holds their only unit. A
                // payload view addresses its union's unit instead.
                move_sites.clearRetainingCapacity();
                if (union_root == null) {
                    for (candidate.whole_uses.items) |stmt| {
                        if (wholeMoveSite(store, solution, &analysis, operand_benefits, local, entry.view, stmt)) |site| try move_sites.append(gpa, site);
                    }
                }
                // A read of the container's scalar bytes observes no stored
                // unit, but it keeps the container read after a whole move.
                // With a mask bit to spare, such reads are observed under
                // it; without one, every whole move counts as read again.
                // A container that holds its unit in every emission can also
                // release a field nothing observes any more while it is still
                // read, which needs those scalar reads observed too. A
                // projected container holds the unit its root gives it, so it
                // qualifies where its root is owned, unless one of its reads
                // is a projection of the same root, which the unit moves on
                // to. Views and tag-union payload views keep their ordinary
                // releases.
                const holding_root: LIR.LocalId = if (materialized_as_alias)
                    local
                else if (analysis.projected_root[@backingInt(local)].get()) |root|
                    @fromBackingInt(root)
                else
                    local;
                // A borrowed parameter holds its unit only in the owned variant,
                // as does what is projected out of one. The variant gains from
                // an early release where a read that keeps what it read is a
                // field's last.
                keeping_reads.clearRetainingCapacity();
                if (is_param[@backingInt(holding_root)]) try collectKeepingReads(gpa, store, solution, &analysis, rc_local, local, candidate.reads.items, &keeping_reads);
                const passes_unit_on = holding_root != local and for (candidate.reads.items) |read| {
                    if (analysis.projected_root[@backingInt(read.target)].get() == @backingInt(holding_root)) break true;
                } else false;
                const death_eligible = union_root == null and !entry.view and !passes_unit_on and
                    (!solution.isBorrowed(local) or !solution.isBorrowed(holding_root) or keeping_reads.items.len != 0) and pieces.items.len < 64;
                const shell_bit: u64 = if ((move_sites.items.len != 0 or death_eligible) and pieces.items.len < 64) @as(u64, 1) << 63 else 0;
                const whole_site_count = move_sites.items.len;
                var ret_must: u64 = ~@as(u64, 0);
                var saw_ret = false;
                // The fields that die at a read whose binding keeps them, alone
                // or with the container. It leaves that binding their only unit.
                var kept_death_mask: u64 = 0;
                const taken_mask: u64 = attempt: while (true) {
                    // A plain refcounted field read that an earlier read of
                    // the same slots dominates, with no write of the
                    // container between them, reads the value that earlier
                    // read bound. While that earlier read is a take, its
                    // binding holds the field's only unit, so the later read
                    // is solved as its alias: it observes the binding, not
                    // the container. A representative whose take the solve
                    // rejects is declined, and its rereads are solved again
                    // as reads of the container.
                    reread_rep.clearRetainingCapacity();
                    try reread_rep.appendNTimes(gpa, .none, candidate.reads.items.len);
                    if (reread_sites.items.len != 0) {
                        rebind_memo.reset();
                        const root_writes = writes.group(candidate_index);
                        reread_stack.clearRetainingCapacity();
                        // In preorder, the reads still on the stack are
                        // exactly the earlier reads of the group dominating
                        // this one, outermost first.
                        for (reread_sites.items, 0..) |site, site_index| {
                            if (site_index == 0 or !order.sameGroup(reread_sites.items[site_index - 1], site)) {
                                reread_stack.clearRetainingCapacity();
                            }
                            while (reread_stack.items.len != 0) {
                                const top = reread_stack.items[reread_stack.items.len - 1].interval;
                                if (top.enter <= site.interval.enter and site.interval.enter < top.leave) break;
                                _ = reread_stack.pop();
                            }
                            const read = candidate.reads.items[site.read_index];
                            for (reread_stack.items) |outer| {
                                if (declined_reps.contains(outer.read_index)) continue;
                                const other = candidate.reads.items[outer.read_index];
                                if (!rereadCandidate(store, layouts, solution, &multi_anchor_groups, other, read_masks.items[outer.read_index], view_demand.items[outer.read_index], true)) continue;
                                if (try dominance.rebindOnPath(gpa, &rebind_memo, other.stmt, read.stmt, root_writes, &dense_writes)) continue;
                                reread_rep.items[site.read_index] = .some(outer.read_index);
                                break;
                            }
                            try reread_stack.append(gpa, site);
                        }
                    }
                    is_reread_rep.clearRetainingCapacity();
                    try is_reread_rep.appendNTimes(gpa, false, candidate.reads.items.len);
                    for (reread_rep.items) |reread| {
                        if (reread.get()) |index| is_reread_rep.items[index] = true;
                    }
                    // A view whose value reaches a consuming operand is solved as the
                    // take of its whole range, and while it is, it holds its slots:
                    // reads through it are its own, solved once it is committed. A
                    // view the solve declines is a borrowed view again, whose reads
                    // are this container's.
                    held_views.clearRetainingCapacity();
                    var held_mask: u64 = 0;
                    for (candidate.reads.items, view_demand.items, read_masks.items) |read, demanded, bit| {
                        if (!demanded) continue;
                        const target_index = @backingInt(read.target);
                        if (declined_takes.contains(target_index)) continue;
                        try held_views.put(gpa, target_index, {});
                        held_mask |= bit;
                    }
                    deferred_takes.clearRetainingCapacity();
                    read_kinds.clearRetainingCapacity();
                    field_restitutions.clearRetainingCapacity();
                    move_sites.shrinkRetainingCapacity(whole_site_count);
                    for (move_sites.items) |*site| site.mask = 0;
                    for (candidate.reads.items, read_masks.items, 0..) |read, bit, read_index| {
                        if (readsThroughHeldView(&analysis, &held_views, read.through, reads_stop)) continue;
                        if (bit == 0) {
                            if (shell_bit != 0) try read_kinds.put(read.stmt, .{ .bit = shell_bit, .consuming = false });
                            continue;
                        }
                        // A reread observes its representative's binding.
                        if (reread_rep.items[read_index] != .none) continue;
                        const target_index = @backingInt(read.target);
                        // A borrowed binding holds no unit of its own, so its read
                        // consumes nothing unless it defines a held view.
                        const demanded = view_demand.items[read_index];
                        const consuming = !solution.isBorrowed(read.target) or (demanded and !declined_takes.contains(target_index));
                        if (demanded and consuming) try deferred_takes.append(gpa, @intCast(read_index));
                        // The definition of a borrowed view, or of a borrowed
                        // struct projection of the container, copies only the
                        // representation; its reads and other uses observe the
                        // slots themselves. A projection that dismantles, which
                        // is solved before this container, is where the
                        // container's unit moves into it.
                        const copies_representation = read.view or
                            (layouts.getLayout(store.getLocal(read.target).layout_idx).tag == .struct_ and
                                result.complete_takes.get(read.stmt) == null);
                        if (!consuming and copies_representation) {
                            if (shell_bit != 0) try read_kinds.put(read.stmt, .{ .bit = shell_bit, .consuming = false });
                            continue;
                        }
                        try read_kinds.put(read.stmt, .{
                            .bit = bit,
                            .consuming = consuming,
                        });

                        // Initial closed field-place restitution capability. The field
                        // binding must have exactly one operand read that holds its
                        // unit, directly or through aliases that each have one, no
                        // read after it, and that read must
                        // be one represented owned position of a direct call whose
                        // result is refined by the explicit alias/discriminant/switch
                        // continuation. This is a total syntactic/metadata boundary:
                        // unsupported continuations simply keep the ordinary schedule.
                        // The binding must also have exactly one definition: a
                        // binding defined elsewhere too can reach the call holding
                        // another value, which must not refill this field.
                        // A boxable field's take releases the slot's recursion
                        // box, so no slot is left for the call to refill.
                        if (!consuming or read.boxable) continue;
                        const carrier = soleOperandCarrier(store, solution, &operand_reads, carrying_stmt, read.target) orelse continue;
                        if (declined_receipts.contains(read.stmt)) continue;
                        // A representative's rereads read its binding, so a
                        // checked call must hand a unit it restores back to
                        // that binding, not to this container's field.
                        if (is_reread_rep.items[read_index]) continue;
                        // A structurally ownership-complete read transfers its
                        // root's unit, which a root receipt returns; it never
                        // records a partial-field receipt for the same call
                        // position. A view and a read through one that does
                        // not cover its record only name the container's
                        // slots, and transfer no root's unit.
                        const read_assign = store.getCFStmtImmediate(read.stmt).assign_ref;
                        if (!analysis.isView(coveredRecord(store, layouts, solution, read_assign.op.source)) and !readsRecordView(store, layouts, solution, read_assign)) {
                            const projection = encodeProjection(read_assign.op);
                            if (projection != null and projectionOwnsAllRc(store, layouts, read_assign.op.source, read.target, projection.?)) continue;
                        }
                        const call_stmt_index = carrying_stmt[@backingInt(carrier)].get() orelse continue;
                        const position = direct_call_position_by_arg.get(@backingInt(carrier));
                        const call_stmt_id: LIR.CFStmtId = @fromBackingInt(call_stmt_index);
                        const call_stmt = store.getCFStmtImmediate(call_stmt_id);
                        if (call_stmt.* != .assign_call) continue;
                        const args = store.getLocalSpan(call_stmt.assign_call.args);
                        if (position >= GuardedList.borrowLen(args) or GuardedList.at(args, position) != carrier) continue;
                        const callee_sig = solution.sigOf(call_stmt.assign_call.proc);
                        if (callee_sig.paramMode(position) != .owned) continue;
                        const outcomes = solution.outcomeSpanForCall(store, @fromBackingInt(@intCast(owner)), call_stmt.assign_call.proc);
                        const refinement = (try arc_solve.findOutcomeRefinement(gpa, store, layouts, call_stmt.assign_call.target, call_stmt.assign_call.next, outcomes, null)) orelse continue;
                        const position_bit = arc_sig.paramBit(position).?;
                        var restitutable: arc_sig.ParamMask = 0;
                        for (solution.sigTable().outcomesOf(.{ .outcomes = outcomes })) |outcome| {
                            restitutable |= outcome.restituted_params;
                        }
                        if ((restitutable & position_bit) == 0) continue;
                        // The caller admits the outcome convention only when
                        // every position a row names is owned: each one must
                        // carry a unit the callee can hand back.
                        if ((restitutable & callee_sig.borrowed_params) != 0) continue;
                        // Nor does it admit an arm whose outcomes disagree
                        // on what they hand back.
                        const refining_branches = store.getCFSwitchBranches(store.getCFStmtImmediate(refinement).switch_stmt.branches);
                        if (arc_sig.defaultOutcomeConflict(solution.sigTable().outcomesOf(.{ .outcomes = outcomes }), refining_branches) != 0) continue;
                        if (!try unreadAfterCall(gpa, store, &dominance, &operand_reads, carrying_stmt, read.target, read.stmt, call_stmt_id)) continue;
                        try field_restitutions.append(gpa, .{
                            .call_arg = .{ .stmt = call_stmt_id, .position = position },
                            .projection = read.stmt,
                            .switch_stmt = refinement,
                            .field_mask = bit,
                            .outcomes = outcomes,
                        });
                    }
                    // A whole use behaves like a borrow of every field at once: no take
                    // may run before it on any path, so the value it moves or observes
                    // is the intact container. A whole use of the union a payload
                    // view dismantles is a whole use of the view's slots.
                    const union_whole_uses: []const LIR.CFStmtId = if (union_root) |root_entry| root_entry.whole_uses.items else &.{};
                    for (candidate.whole_uses.items, 0..) |stmt, use_index| {
                        const observed = if (entry.view or union_root != null)
                            ~@as(u64, 0)
                        else
                            wholeUseObservation(whole_use_reads.items[use_index], pieces.items, rc_mask);
                        const slot = try read_kinds.getOrPut(stmt);
                        if (slot.found_existing) {
                            slot.value_ptr.bit |= observed;
                            slot.value_ptr.consuming = false;
                        } else {
                            slot.value_ptr.* = .{ .bit = observed, .consuming = false };
                        }
                        slot.value_ptr.whole_use = true;
                    }
                    for (union_whole_uses) |stmt| {
                        const slot = try read_kinds.getOrPut(stmt);
                        if (slot.found_existing) {
                            slot.value_ptr.bit = ~@as(u64, 0);
                            slot.value_ptr.consuming = false;
                            slot.value_ptr.union_whole_use = false;
                        } else {
                            slot.value_ptr.* = .{ .bit = ~@as(u64, 0), .consuming = false, .union_whole_use = true };
                        }
                        slot.value_ptr.whole_use = true;
                    }
                    if (shell_bit != 0) {
                        for (candidate.alias_defs.items) |stmt| {
                            const slot = try read_kinds.getOrPut(stmt);
                            if (slot.found_existing) slot.value_ptr.bit |= shell_bit else slot.value_ptr.* = .{ .bit = shell_bit, .consuming = false };
                        }
                    }
                    // A result lent by the container as one value reads stored
                    // units the lender does not name, so each mention of it, and
                    // of every binding borrowed onward from it, is a borrow of
                    // every field at once, exactly like a whole use.
                    const union_lent_results: []const LIR.LocalId = if (union_root) |root_entry| root_entry.lent_results.items else &.{};
                    for ([_][]const LIR.LocalId{ candidate.lent_results.items, union_lent_results }, [_]bool{ false, true }) |lent_results, lent_by_union| for (lent_results) |lent| {
                        try collectBorrowForest(gpa, store, &analysis, borrow_child_heads, borrow_child_edges.items, &borrow_stack, &forest, forest_mark, @backingInt(lent));
                        for (forest.items) |borrower| {
                            forest_mark[borrower] = false;
                            for (analysis.mentions.group(borrower)) |mention| {
                                const slot = try read_kinds.getOrPut(@fromBackingInt(mention));
                                const only_union = lent_by_union and (!slot.found_existing or slot.value_ptr.union_whole_use);
                                slot.value_ptr.* = .{ .bit = ~@as(u64, 0), .consuming = false, .union_whole_use = only_union, .borrowed = ~@as(u64, 0), .shared = ~@as(u64, 0) };
                            }
                        }
                    };
                    // A borrowed field read binds a name that reads the field's stored
                    // unit at every later mention, without holding a unit of its own, and
                    // every binding borrowed onward from it does the same. Each such
                    // mention is a borrow observation of that field, except a consuming
                    // operand of exactly one of those bindings, which is a candidate take
                    // of the field at the operand itself: no take of the field may run
                    // before any observation on any path. A view whose value reaches a
                    // consuming operand is such a binding exactly when its take is
                    // declined.
                    var forced_poison: u64 = 0;
                    operand_sites.clearRetainingCapacity();
                    for (candidate.reads.items, read_masks.items, view_demand.items, reread_rep.items) |read, bit, demanded, reread| {
                        if (bit == 0) continue;
                        // A reread and everything borrowed from it read the
                        // binding of its representative, which holds the
                        // field's unit.
                        if (reread != .none) continue;
                        if (readsThroughHeldView(&analysis, &held_views, read.through, reads_stop)) continue;
                        const target_index = @backingInt(read.target);
                        if (!solution.isBorrowed(read.target)) continue;
                        if (demanded and !declined_takes.contains(target_index)) continue;
                        // A later complete read materialized as this read's
                        // alias names the same stored unit, so the mentions of
                        // everything borrowed from it observe this field too,
                        // although its solved borrow source is the root.
                        var alias_cursor: usize = 0;
                        var forest_root: u32 = target_index;
                        forests: while (true) {
                            try collectBorrowForest(gpa, store, &analysis, borrow_child_heads, borrow_child_edges.items, &borrow_stack, &forest, forest_mark, forest_root);
                            for (forest.items) |borrower| {
                                for (analysis.mentions.group(borrower)) |mention| {
                                    const stmt: LIR.CFStmtId = @fromBackingInt(mention);
                                    // An operand whose value reaches it through a
                                    // binding holding a unit of its own consumes
                                    // that unit, so it only observes this field.
                                    // No operand moves a boxable field's unit: it
                                    // would leave the field's recursion box behind.
                                    const site_use = if (read.boxable) null else if (operandSiteUse(store, solution, &analysis, @fromBackingInt(@intCast(owner)), operand_benefits, rc_local, forest_mark, forest_root, stmt, .unboxed)) |use|
                                        if (valuePathHoldsUnit(&analysis, solution, &result, use.operand, forest_root)) null else use
                                    else
                                        null;
                                    // A call passed the read value observes the
                                    // fields its callee reads.
                                    const call_reads = if (solution.namesValueOf(@fromBackingInt(borrower), read.target)) part_calls.reads(read, bit, stmt) else bit;
                                    if (site_use) |use| {
                                        // A callee that reads only some of the
                                        // part's fields receives only their units
                                        // (`moveRetain`). The part is no take
                                        // there, and the others stay with the
                                        // container, so a caller of this
                                        // procedure can keep them.
                                        if (part_calls.receivesSome(read, bit, stmt, use.operand)) {
                                            const slot = try read_kinds.getOrPut(stmt);
                                            if (!slot.found_existing) {
                                                slot.value_ptr.* = .{ .bit = call_reads, .consuming = false };
                                            } else {
                                                slot.value_ptr.union_whole_use = false;
                                                if (slot.value_ptr.consuming and !slot.value_ptr.site) {
                                                    forced_poison |= call_reads;
                                                } else {
                                                    slot.value_ptr.bit |= call_reads;
                                                }
                                            }
                                            slot.value_ptr.borrow(call_reads);
                                            try move_sites.append(gpa, .{
                                                .stmt = stmt,
                                                .next = use.next,
                                                .position = use.position,
                                                .value = use.operand,
                                                .part = .{ .mask = bit, .base = read.slots.first },
                                                .owned_variant = isBorrowedCallPosition(store, solution, stmt, use.position),
                                                .received = call_reads,
                                            });
                                            continue;
                                        }
                                    }
                                    // A call that reads none of them keeps only
                                    // the representation read.
                                    const seen_bit = if (site_use != null) bit else if (call_reads != 0) call_reads else shell_bit;
                                    if (seen_bit == 0) continue;
                                    const slot = try read_kinds.getOrPut(stmt);
                                    if (slot.found_existing) slot.value_ptr.union_whole_use = false;
                                    if (site_use) |use| {
                                        if (!slot.found_existing) {
                                            slot.value_ptr.* = .{ .bit = bit, .consuming = true, .site = true };
                                            try operand_sites.append(gpa, .{ .stmt = stmt, .next = use.next, .position = use.position, .bit = bit });
                                        } else if (slot.value_ptr.site and slot.value_ptr.consuming and (slot.value_ptr.bit & bit) == 0) {
                                            // Another field of this container consumed
                                            // at a different position of the same statement.
                                            slot.value_ptr.bit |= bit;
                                            try operand_sites.append(gpa, .{ .stmt = stmt, .next = use.next, .position = use.position, .bit = bit });
                                        } else {
                                            slot.value_ptr.consuming = false;
                                            slot.value_ptr.site = false;
                                            slot.value_ptr.bit |= bit;
                                        }
                                    } else if (!slot.found_existing) {
                                        slot.value_ptr.* = .{ .bit = seen_bit, .consuming = false };
                                    } else if (slot.value_ptr.consuming and !slot.value_ptr.site) {
                                        forced_poison |= seen_bit;
                                    } else {
                                        slot.value_ptr.consuming = false;
                                        slot.value_ptr.site = false;
                                        slot.value_ptr.bit |= seen_bit;
                                    }
                                    slot.value_ptr.borrow(seen_bit);
                                    // Where some of a struct's fields are
                                    // observed past its consumer, the others
                                    // can still move there.
                                    if (site_use) |use| {
                                        if (union_root == null and partMoves(store, layouts, bit, use.operand)) {
                                            try move_sites.append(gpa, .{
                                                .stmt = stmt,
                                                .next = use.next,
                                                .position = use.position,
                                                .value = use.operand,
                                                .part = .{ .mask = bit, .base = read.slots.first },
                                                .owned_variant = isBorrowedCallPosition(store, solution, stmt, use.position),
                                            });
                                        }
                                    }
                                }
                            }
                            try observeProjectionAliases(gpa, store, layouts, &analysis, &result, &path_takes, forest.items, forest_mark, if (entry.view) null else .{ .representative = target_index, .container = local }, bit, &read_kinds, &forced_poison, &alias_observers, &queued_observers);
                            for (forest.items) |borrower| forest_mark[borrower] = false;
                            if (entry.view) break :forests;
                            while (alias_cursor < candidate.equivalenced_reads.items.len) {
                                const deferred = candidate.equivalenced_reads.items[alias_cursor];
                                alias_cursor += 1;
                                if (deferred.representative != read.target) continue;
                                if (!solution.isBorrowed(deferred.read.target)) continue;
                                if (!representativeHoldsTake(store, layouts, &analysis, &result, &path_takes, deferred.representative)) continue;
                                forest_root = @backingInt(deferred.read.target);
                                continue :forests;
                            }
                            break :forests;
                        }
                        // A borrowed alias of a member holding a take reads
                        // the field this read names at every mention of its
                        // own forest. It carries the member's value, not
                        // necessarily this read's, so its mentions only
                        // observe the field.
                        var observer_cursor: usize = 0;
                        while (observer_cursor < alias_observers.items.len) : (observer_cursor += 1) {
                            try collectBorrowForest(gpa, store, &analysis, borrow_child_heads, borrow_child_edges.items, &borrow_stack, &forest, forest_mark, alias_observers.items[observer_cursor]);
                            for (forest.items) |borrower| {
                                for (analysis.mentions.group(borrower)) |mention| {
                                    try observeFields(&read_kinds, &forced_poison, @fromBackingInt(mention), bit);
                                }
                            }
                            try observeProjectionAliases(gpa, store, layouts, &analysis, &result, &path_takes, forest.items, forest_mark, null, bit, &read_kinds, &forced_poison, &alias_observers, &queued_observers);
                            for (forest.items) |borrower| forest_mark[borrower] = false;
                        }
                        alias_observers.clearRetainingCapacity();
                        queued_observers.clearRetainingCapacity();
                    }

                    var candidate_mask: u64 = 0;
                    var kinds_mask_it = read_kinds.valueIterator();
                    while (kinds_mask_it.next()) |kind| {
                        if (kind.consuming) candidate_mask |= kind.bit;
                    }
                    candidate_mask &= rc_mask;
                    ret_must = ~@as(u64, 0);
                    saw_ret = false;
                    death_sites.clearRetainingCapacity();
                    kept_death_mask = 0;
                    // A view holding its slots reads them itself, so its
                    // container's observations do not cover them.
                    const dying_mask = rc_mask & ~held_mask;
                    // A projected container whose reads observe no unit has
                    // nothing to release early: taking its root's unit would
                    // only make its definition keep the root alive.
                    const observes_a_unit = holding_root == local or observes: {
                        var kinds = read_kinds.valueIterator();
                        while (kinds.next()) |kind| {
                            if (kind.bit & rc_mask != 0) break :observes true;
                        }
                        break :observes false;
                    };
                    const wants_deaths = death_eligible and dying_mask != 0 and
                        read_kinds.count() != 0 and observes_a_unit;
                    const solved_mask: u64 = solve: {
                        if (candidate_mask == 0 and move_sites.items.len == 0 and !wants_deaths) break :solve 0;
                        var poison: u64 = 0;
                        // A borrowed payload view supplies no unit of its own. Only producing
                        // its union root again restores fresh fields across a loop back edge;
                        // recreating the view still observes the same stored units. An owned
                        // parameter has no defining statement in the body, so no loop back
                        // edge can restore its fields.
                        const fresh_def = if (union_root) |root| root.def_stmt.get() else candidate.def_stmt.get();
                        const redefinition: ?LIR.CFStmtId = if (candidate.join_starts.items.len == 0) fresh_def else null;
                        try future_fields.compute(gpa, store, solution, local, proc_graphs[owner], &read_kinds, field_restitutions.items, redefinition);
                        for (candidate.reads.items) |read| {
                            const kind = read_kinds.getPtr(read.stmt) orelse continue;
                            if (!kind.consuming) continue;
                            const definition = store.getCFStmtImmediate(read.stmt).assign_ref;
                            if (future_fields.observed(definition.next) & kind.bit != 0) {
                                kind.consuming = false;
                                if (!solution.isBorrowed(read.target) and !read.boxable and union_root == null and partMoves(store, layouts, kind.bit, read.target)) {
                                    try move_sites.append(gpa, .{
                                        .stmt = read.stmt,
                                        .next = definition.next,
                                        .position = 0,
                                        .value = read.target,
                                        .part = .{ .mask = kind.bit, .base = read.slots.first },
                                        .at_read = true,
                                    });
                                }
                            }
                        }
                        // An operand takes the field only as the last observation of
                        // it on every path; an earlier one retains for its consumer.
                        for (operand_sites.items) |site| {
                            const kind = read_kinds.getPtr(site.stmt) orelse continue;
                            if (!kind.consuming) continue;
                            if (future_fields.observed(site.next) & kind.bit != 0) kind.consuming = false;
                        }
                        candidate_mask = 0;
                        var demoted_it = read_kinds.valueIterator();
                        while (demoted_it.next()) |kind| {
                            if (kind.consuming) candidate_mask |= kind.bit;
                        }
                        var moved_mask: u64 = 0;
                        for (move_sites.items) |*site| {
                            // A container nothing reads after the move or
                            // beside it is not retained for it: its whole
                            // unit moves. A field another operand of the
                            // statement reads through a borrow stays in the
                            // container's unit while the receiver runs, so
                            // the receiver's unit of it is never the only one
                            // that borrow relies on.
                            const observed = future_fields.observed(site.next);
                            const kind = read_kinds.get(site.stmt) orelse dismantleInvariant("ARC dismantle lost a move's observation");
                            if (site.part) |part| {
                                // A part nothing observes any more is a take.
                                // Beside a use of the whole container, the
                                // container's own unit is that use's.
                                const beside = if (site.at_read) kind.borrowed else kind.shared;
                                site.mask = if (kind.whole_use or kind.consuming) 0 else rc_mask & part.mask & ~(observed | beside);
                            } else {
                                site.mask = if (observed == 0 and kind.borrowed == 0 and shell_bit != 0) 0 else rc_mask & ~(observed | kind.borrowed);
                            }
                            site.mask &= site.received;
                            moved_mask |= site.mask;
                        }
                        if (wants_deaths) {
                            // A parameter receives its value where its
                            // body begins, a join parameter where its joins'
                            // bodies begin. A self-tail loop parameter that
                            // is also a procedure parameter receives its value
                            // through the join's parameters on every arrival,
                            // including the entering jump, so its body begins
                            // at its joins' bodies as well.
                            const is_join_param = solution.isJoinParam(local);
                            const prologue_after: ?LIR.CFStmtId = if (redefinition) |def_stmt|
                                (if (body_clone.linearNextOrNull(store.getCFStmtImmediate(def_stmt).*)) |next|
                                    dynamicPrologueTail(store, next, local) orelse def_stmt
                                else
                                    def_stmt)
                            else if (!is_join_param and candidate.def_count == 0)
                                dynamicPrologueTail(store, spine_start, local)
                            else
                                null;
                            const param_prologue_start: ?LIR.CFStmtId = if (redefinition == null and !is_join_param and candidate.def_count == 0 and prologue_after != null)
                                spine_start
                            else
                                null;
                            const param_body: ?LIR.CFStmtId = if (!is_join_param and candidate.def_count == 0 and prologue_after == null) spine_start else null;
                            const join_param_bodies: ?*const JoinParamBodies = if (is_join_param) &proc_join_param_bodies[owner] else null;
                            try collectFieldDeaths(gpa, store, &future_fields, proc_graphs[owner], local, &read_kinds, prologue_after, param_prologue_start, param_body, join_param_bodies, dying_mask, held_mask != 0, &death_sites);
                            for (keeping_reads.items) |keeping| {
                                const kind = read_kinds.get(keeping) orelse continue;
                                const next = body_clone.linearNextOrNull(store.getCFStmtImmediate(keeping).*).?;
                                kept_death_mask |= dying_mask & kind.bit & ~future_fields.observed(next);
                            }
                        }
                        if (candidate_mask == 0 and moved_mask == 0) break :solve 0;
                        body_states.clearRetainingCapacity();
                        flow_frames.clearRetainingCapacity();
                        try flow_frames.append(gpa, .{ .cursor = spine_start, .state = .{ .may = 0, .must = 0 } });
                        for (candidate.reread_starts.items) |start| {
                            try flow_frames.append(gpa, .{ .cursor = start, .state = .{ .may = 0, .must = 0 } });
                        }
                        for (candidate.join_starts.items, 0..) |start, index| {
                            if (index == 0) continue;
                            try flow_frames.append(gpa, .{ .cursor = start, .state = .{ .may = 0, .must = 0 } });
                        }
                        if (candidate.join_starts.items.len != 0 and is_param[@backingInt(local)]) {
                            if (param_bodies.get(local)) |entry_body| {
                                if (entry_body.get()) |start| {
                                    try flow_frames.append(gpa, .{ .cursor = start, .state = .{ .may = 0, .must = 0 } });
                                }
                            }
                        }
                        var steps: usize = 0;
                        // Each statement is re-walked at most once per lattice step of its
                        // reaching state; 2 bits per tracked field bound the lattice height.
                        const step_limit = (store.cfStmtCount() + 1) * (2 * 64 + 1);
                        flow: while (flow_frames.pop()) |frame| {
                            var cursor = frame.cursor;
                            var state = frame.state;
                            chain: while (true) {
                                steps += 1;
                                if (steps > step_limit) {
                                    poison = ~@as(u64, 0);
                                    break :flow;
                                }
                                // Reaching the container's single value-producing definition
                                // again, through a loop back edge, starts the next
                                // iteration's fresh value with every field intact; the
                                // previous value is dead past its redefinition exactly as it
                                // is past an explicit join-cell write.
                                if (redefinition) |def_stmt| if (cursor == def_stmt) {
                                    state = .{ .may = 0, .must = 0 };
                                };
                                if (read_kinds.getPtr(cursor)) |kind| {
                                    kind.visited = true;
                                    if (kind.consuming) {
                                        // A take where the field may already be gone would
                                        // double-consume its unit on that path.
                                        poison |= state.may & kind.bit;
                                        state.may |= kind.bit;
                                        state.must |= kind.bit;
                                    } else {
                                        // A borrow after a possible take would observe the
                                        // taker's mutation instead of the original field.
                                        poison |= state.may & kind.bit;
                                    }
                                }
                                if (straight_next[@backingInt(cursor)].get()) |straight| {
                                    cursor = @fromBackingInt(straight);
                                    continue :chain;
                                }
                                switch (store.getCFStmtImmediate(cursor).*) {
                                    inline .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .debug, .expect, .incref, .decref, .decref_if_initialized, .free, .dyn => |stmt| cursor = stmt.next,
                                    .set_local => |stmt| {
                                        // The value operand above still observes the old
                                        // definition. Only the explicit write starts a fresh
                                        // intact field domain for the next loop iteration.
                                        if (stmt.target == local) state = .{ .may = 0, .must = 0 };
                                        cursor = stmt.next;
                                    },
                                    .join => |stmt| {
                                        cursor = stmt.remainder;
                                    },
                                    .switch_stmt => |stmt| {
                                        const heads = store.getCFSwitchBranches(stmt.branches);
                                        for (0..GuardedList.borrowLen(heads)) |i| {
                                            const branch = GuardedList.at(heads, i);
                                            const restored = restoredFieldMaskForBranch(solution, field_restitutions.items, cursor, branch.value);
                                            try flow_frames.append(gpa, .{
                                                .cursor = branch.body,
                                                .state = .{ .may = state.may & ~restored, .must = state.must & ~restored },
                                            });
                                        }
                                        const default_restored = restoredFieldMaskForDefault(solution, store, field_restitutions.items, cursor);
                                        state.may &= ~default_restored;
                                        state.must &= ~default_restored;
                                        cursor = stmt.default_branch;
                                    },
                                    .jump => |stmt| {
                                        // Control continues at the join's body; meet this
                                        // path's state into it and re-walk on change. A jump
                                        // to a join declared before the definition leaves
                                        // the candidate's region—a loop back edge or an
                                        // enclosing early exit—so it ends this path like a
                                        // return would. Reads living past it are never
                                        // visited, which keeps their fields residual.
                                        const body = join_bodies.get(@backingInt(stmt.target)) orelse break :chain;
                                        const slot = try body_states.getOrPut(body);
                                        if (slot.found_existing) {
                                            const merged = FlowState.meet(slot.value_ptr.*, state);
                                            if (FlowState.eql(merged, slot.value_ptr.*)) break :chain;
                                            slot.value_ptr.* = merged;
                                            try flow_frames.append(gpa, .{ .cursor = body, .state = merged });
                                        } else {
                                            slot.value_ptr.* = state;
                                            try flow_frames.append(gpa, .{ .cursor = body, .state = state });
                                        }
                                        break :chain;
                                    },
                                    .switch_initialized_payload => |stmt| {
                                        try flow_frames.append(gpa, .{ .cursor = stmt.initialized_branch, .state = state });
                                        cursor = stmt.uninitialized_branch;
                                    },
                                    .str_match => |stmt| {
                                        try flow_frames.append(gpa, .{ .cursor = stmt.on_match, .state = state });
                                        cursor = stmt.on_miss;
                                    },
                                    .str_match_set => |stmt| {
                                        const arms = store.getStrMatchArms(stmt.arms);
                                        for (0..GuardedList.borrowLen(arms)) |i| {
                                            try flow_frames.append(gpa, .{ .cursor = GuardedList.at(arms, i).on_match, .state = state });
                                        }
                                        cursor = stmt.on_miss;
                                    },
                                    .ret => {
                                        // The pieces every path to this return has taken.
                                        ret_must &= state.must;
                                        saw_ret = true;
                                        break :chain;
                                    },
                                    .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {
                                        break :chain;
                                    },
                                }
                            }
                        }

                        // A read the flow never reached sits outside the verified region;
                        // its field keeps ordinary retains and residual release.
                        var kinds_it = read_kinds.valueIterator();
                        while (kinds_it.next()) |kind| {
                            if (!kind.visited and !kind.union_whole_use) poison |= kind.bit;
                        }

                        poison |= forced_poison;
                        // A call the flow never reached sits outside the
                        // verified region, and a poisoned field keeps its
                        // ordinary retain and residual release.
                        for (move_sites.items) |*site| {
                            const kind = read_kinds.get(site.stmt) orelse dismantleInvariant("ARC dismantle lost a move's observation");
                            site.mask = if (kind.visited) site.mask & ~poison else 0;
                        }
                        break :solve candidate_mask & ~poison;
                    };
                    // An owned-demanded read whose binding stays borrowed is no take,
                    // so its later mentions observe its slots: solve again with them.
                    var declined_any = false;
                    for (deferred_takes.items) |read_index| {
                        const read = candidate.reads.items[read_index];
                        const bit = read_masks.items[read_index];
                        const kind = read_kinds.get(read.stmt) orelse dismantleInvariant("ARC dismantle lost a deferred take's read");
                        if (kind.consuming and (solved_mask & bit) == bit) continue;
                        try declined_takes.put(gpa, @backingInt(read.target), {});
                        declined_any = true;
                    }
                    // A receipt's read that is no take leaves the field in the
                    // container, so its call returns nothing to it, and the
                    // observations past the call must be visible again.
                    for (field_restitutions.items) |receipt| {
                        const kind = read_kinds.get(receipt.projection) orelse dismantleInvariant("ARC dismantle lost a receipt's projection");
                        if (kind.consuming and (solved_mask & receipt.field_mask) == receipt.field_mask) continue;
                        try declined_receipts.put(receipt.projection, {});
                        declined_any = true;
                    }
                    // A representative that is no take leaves the field in the
                    // container, where its rereads must read it.
                    for (reread_rep.items) |reread| {
                        const index = reread.get() orelse continue;
                        if (declined_reps.contains(index)) continue;
                        const read = candidate.reads.items[index];
                        const bit = read_masks.items[index];
                        const kind = read_kinds.get(read.stmt) orelse dismantleInvariant("ARC dismantle lost a reread representative's read");
                        if (kind.consuming and (solved_mask & bit) == bit) continue;
                        try declined_reps.put(gpa, index, {});
                        declined_any = true;
                    }
                    if (!declined_any) break :attempt solved_mask;
                };
                // A whole move into a callee position whose owned emission
                // takes a slot the move gives up leaves the callee that
                // slot's only unit. A borrowed position receives the
                // container only in its owned variant, which ARC demands at
                // the site, so a site there that feeds no take is none.
                var feeding_move_mask: u64 = 0;
                for (move_sites.items) |*site| {
                    const feeds = try moveFeedsTakes(gpa, store, layouts, &param_benefit_slots, component_of_proc, component, pieces.items, site.*);
                    if (site.owned_variant and feeds == 0) site.mask = 0;
                    feeding_move_mask |= feeds;
                }
                var moved_mask: u64 = 0;
                for (move_sites.items) |site| moved_mask |= site.mask;
                if (taken_mask == 0 and moved_mask == 0 and kept_death_mask == 0 and death_sites.items.len == 0) continue;

                // Accepted. The committed field-place domain is the layout's
                // refcounted slots. ARC owns the path-sensitive residual mask
                // and release normalization.

                // A parameter solved borrowed dismantles only in emissions whose
                // demand vector overrides it to owned; everything else applies to
                // every emission of its proc.
                const projection_root = if (materialized_as_alias) null else analysis.projected_root[@backingInt(local)].get();
                const projected = projection_root != null and union_root == null;
                if (projected and no_hold[@backingInt(local)]) continue;
                const activation_root: LIR.LocalId = if (projected)
                    @fromBackingInt(projection_root.?)
                else if (held_union) |view|
                    @fromBackingInt(view)
                else
                    local;
                // The local whose binding tells an emission whether these
                // takes apply: a held union's payload view binds no unit.
                const take_root: LIR.LocalId = if (held_union) |view| @fromBackingInt(view) else local;
                // A view holds its slots exactly in the emissions its own take
                // applies to.
                const owned_only = if (entry.view)
                    !result.take_bindings[candidate_index]
                else if (held_union) |view|
                    !result.take_bindings[view]
                else
                    solution.isBorrowed(local) and solution.isBorrowed(activation_root) and union_root == null;
                // A container nothing takes from dismantles for its whole
                // moves or field deaths alone only when it holds its unit in
                // every emission, one of those moves feeds a callee's take, or
                // a field dies at a read that keeps it: a borrowed parameter
                // would otherwise gain an owned variant whose one difference
                // is where a retained unit is released.
                if (taken_mask == 0 and owned_only and feeding_move_mask == 0 and kept_death_mask == 0) continue;
                // The variants committed for this payload's union, whose
                // slots and pieces come before this one's. A mask has no room
                // for the pieces of one more variant past its last bit, so
                // that variant keeps its whole release.
                const containers = if (owned_only) &result.owned_only_containers else &result.containers;
                const union_local: ?LIR.LocalId = if (union_root != null) @fromBackingInt(analysis.view_root.items[@backingInt(local)].get().?) else null;
                const prior_variants: ?Container = if (union_local) |root| containers.get(root) else null;
                const first_piece: u32 = if (prior_variants) |prior| @intCast(prior.pieces.len) else 0;
                if (first_piece + pieces.items.len > 64) continue;
                const first_slot: u32 = if (prior_variants) |prior| blk: {
                    const last = prior.payload_views[prior.payload_views.len - 1];
                    break :blk last.slot_base + ProductFields.of(store, layouts, last.view).?.slotCount();
                } else 0;
                // A parameter whose every stored unit is taken on every
                // returning path: borrowing it saves no caller any work.
                if (owned_only and !entry.view and !projected and is_param[candidate_index] and
                    saw_ret and taken_mask == rc_mask and (ret_must & rc_mask) == rc_mask)
                {
                    if (param_info.get(candidate_index)) |info| {
                        if (!info.ambiguous and !solution.isPinnedProc(@fromBackingInt(info.proc))) {
                            component_totals[info.proc] |= arc_sig.paramBit(info.position).?;
                        }
                    }
                }
                if (projected) {
                    // The projection read itself moves the outer unit into this
                    // container in precisely those emissions where the root is owned.
                    // Publishing the binding edge makes the ordinary ARC transfer and
                    // certifier machinery carry that unit; no retain is suppressed
                    // without the explicit complete-projection receipt.
                    try result.complete_takes.put(candidate.def_stmt.get().?, activation_root);
                    try undo.append(gpa, .{ .complete_take = candidate.def_stmt.get().? });
                    // Every read on the access path up to the root carries
                    // this take. A borrowed read canonicalized to a dominating
                    // representative is that representative's alias, so the
                    // mark and the rest of the walk go through the
                    // representative. An owned canonicalized read keeps its
                    // own unit, so the walk stops at that activation root.
                    // Marks always extend to the root, so a marked ancestor
                    // ends the walk.
                    var on_path = path_source[@backingInt(local)];
                    while (on_path.get()) |read| {
                        if (read == @backingInt(activation_root)) break;
                        const node = if (solution.isBorrowed(@fromBackingInt(read)))
                            (projected_container[read].get() orelse read)
                        else
                            read;
                        if (node == @backingInt(activation_root) or path_takes.isMarked(node)) break;
                        try undo.append(gpa, .{ .path_take = @fromBackingInt(node) });
                        path_takes.mark(node);
                        on_path = path_source[node];
                    }
                    if (solution.isBorrowed(local)) {
                        if (owned_only) {
                            result.owned_only_binding_roots.items[@backingInt(local)] = .some(@backingInt(activation_root));
                            try undo.append(gpa, .{ .binding_root = local });
                        } else {
                            result.take_bindings[@backingInt(local)] = true;
                            try undo.append(gpa, .{ .take_binding = local });
                        }
                    }
                }
                const stored_pieces = try result.arena.allocator().dupe(SlotRange, pieces.items);
                var moved_ranges = std.ArrayList(SlotRange).empty;
                for (candidate.reads.items, read_masks.items) |read, bit| {
                    if (bit == 0 or (taken_mask & bit) != bit) continue;
                    // A read consumes at the read only when its target is solved
                    // owned or it defines a held view; its take spares the retain
                    // the target would pay.
                    if (!(read_kinds.get(read.stmt) orelse continue).consuming) continue;
                    const take = Take{ .root = take_root, .field_mask = shiftedPieces(bit, first_piece) };
                    if (is_param[candidate_index] and @popCount(bit) > 1) try moved_ranges.append(result.arena.allocator(), read.slots);
                    if (owned_only) {
                        try result.owned_only_takes.put(read.stmt, take);
                        try undo.append(gpa, .{ .owned_only_take = read.stmt });
                        // A target solved owned holds its own unit in every emission;
                        // the take only spares its retain. A held view's target is
                        // solved borrowed and holds its slots exactly in the
                        // emissions the take applies to, so its binding is overridden
                        // to owned there; a borrowed binding has exactly one defining
                        // read, so exactly one root authorizes the override.
                        if (!solution.isBorrowed(read.target)) continue;
                        const target_index = @backingInt(read.target);
                        if (result.owned_only_binding_roots.items[target_index].get()) |prior| {
                            if (prior != @backingInt(activation_root)) dismantleInvariant("ARC owned-only field binding had conflicting parameter roots");
                        }
                        result.owned_only_binding_roots.items[target_index] = .some(@backingInt(activation_root));
                        try undo.append(gpa, .{ .binding_root = read.target });
                    } else {
                        try result.takes.put(read.stmt, take);
                        result.take_bindings[@backingInt(read.target)] = true;
                        try undo.append(gpa, .{ .take = read.stmt });
                        try undo.append(gpa, .{ .take_binding = read.target });
                    }
                }
                for (operand_sites.items) |site| {
                    if ((taken_mask & site.bit) != site.bit) continue;
                    const kind = read_kinds.get(site.stmt) orelse continue;
                    if (!kind.consuming) continue;
                    const take = Take{ .root = take_root, .field_mask = shiftedPieces(site.bit, first_piece) };
                    if (is_param[candidate_index] and @popCount(site.bit) > 1) try moved_ranges.append(result.arena.allocator(), maskRange(pieces.items, site.bit));
                    const key = CallArg{ .stmt = site.stmt, .position = site.position };
                    if (owned_only) {
                        try result.owned_only_operand_takes.put(gpa, key, take);
                        try undo.append(gpa, .{ .owned_only_operand_take = key });
                    } else {
                        try result.operand_takes.put(gpa, key, take);
                        try undo.append(gpa, .{ .operand_take = key });
                    }
                }
                for (candidate.reads.items, reread_rep.items) |read, reread| {
                    const index = reread.get() orelse continue;
                    const representative = candidate.reads.items[index];
                    if (!(read_kinds.get(representative.stmt) orelse dismantleInvariant("ARC dismantle committed a reread of an unsolved read")).consuming) {
                        dismantleInvariant("ARC dismantle committed a reread whose representative is no take");
                    }
                    try reread_aliases.putNoClobber(gpa, @backingInt(read.stmt), .{ .target = read.target, .representative = representative.target });
                    try undo.append(gpa, .{ .reread_alias = @backingInt(read.stmt) });
                }
                // A view whose definition took its slots is a container of its
                // own, solved next.
                for (candidate.reads.items, read_masks.items) |read, bit| {
                    if (!read.view or bit == 0 or (taken_mask & bit) != bit) continue;
                    if (!(read_kinds.get(read.stmt) orelse continue).consuming) continue;
                    if (!solution.isBorrowed(read.target)) continue;
                    try solve_queue.append(gpa, .{ .local = @backingInt(read.target), .view = true });
                    for (analysis.heldUnionReads(@backingInt(read.target))) |payload| {
                        if (!analysis.dismantlesHeldUnion(payload)) continue;
                        try solve_queue.append(gpa, .{ .local = payload.view, .view = false, .held_union_payload = true });
                    }
                }
                for (field_restitutions.items) |receipt| {
                    const kind = read_kinds.get(receipt.projection) orelse dismantleInvariant("ARC dismantle lost a receipt's projection");
                    if (!kind.consuming or (taken_mask & receipt.field_mask) != receipt.field_mask) dismantleInvariant("ARC dismantle committed a receipt whose read is no take");
                    const receipt_mask = shiftedPieces(receipt.field_mask, first_piece);
                    const slot = try result.field_restitution_args.getOrPut(gpa, receipt.call_arg);
                    if (slot.found_existing) {
                        if (slot.value_ptr.place.root != local or
                            slot.value_ptr.place.field_mask != receipt_mask or
                            slot.value_ptr.projection != receipt.projection or
                            slot.value_ptr.refinement != receipt.switch_stmt)
                        {
                            dismantleInvariant("ARC field restitution call argument had conflicting committed places");
                        }
                    } else {
                        slot.value_ptr.* = .{
                            .place = .{ .root = local, .field_mask = receipt_mask },
                            .projection = receipt.projection,
                            .refinement = receipt.switch_stmt,
                        };
                        try undo.append(gpa, .{ .restitution = receipt.call_arg });
                    }
                }
                if (union_root) |view_root_entry| {
                    const variant = view_root_entry.readOf(@backingInt(local));
                    const variant_mask = shiftedPieces(rc_mask, first_piece);
                    const arena = result.arena.allocator();
                    const every_piece = try arena.alloc(SlotRange, first_piece + pieces.items.len);
                    if (prior_variants) |prior| @memcpy(every_piece[0..first_piece], prior.pieces);
                    for (every_piece[first_piece..], pieces.items) |*placed, piece| {
                        placed.* = .{ .first = first_slot + piece.first, .count = piece.count };
                    }
                    const variants = try arena.alloc(PayloadView, if (prior_variants) |prior| prior.payload_views.len + 1 else 1);
                    if (prior_variants) |prior| {
                        @memcpy(variants[0..prior.payload_views.len], prior.payload_views);
                        for (variants[0..prior.payload_views.len]) |*earlier| earlier.view_assigned = false;
                    }
                    variants[variants.len - 1] = .{
                        .view = local,
                        .rereads = try arena.dupe(LIR.LocalId, variant.rereads.items),
                        .variant_index = variant.variant_index,
                        .tag_discriminant = variant.tag_discriminant,
                        .slot_base = first_slot,
                        .piece_mask = variant_mask,
                        .view_assigned = prior_variants == null and variant.rereads.items.len == 0,
                    };
                    try containers.put(union_local.?, .{
                        .layout_idx = store.getLocal(union_local.?).layout_idx,
                        .pieces = every_piece,
                        .full_mask = variant_mask | if (prior_variants) |prior| prior.full_mask else 0,
                        .payload_views = variants,
                    });
                    try undo.append(gpa, .{ .union_container = .{ .union_local = union_local.?, .owned_only = owned_only, .prior = prior_variants } });
                } else if (owned_only) {
                    try result.owned_only_containers.put(local, .{ .layout_idx = local_layout_idx, .pieces = stored_pieces, .full_mask = rc_mask, .moved_ranges = moved_ranges.items });
                    try undo.append(gpa, .{ .owned_only_container = local });
                } else {
                    try result.containers.put(local, .{ .layout_idx = local_layout_idx, .pieces = stored_pieces, .full_mask = rc_mask, .moved_ranges = moved_ranges.items });
                    try undo.append(gpa, .{ .container = local });
                }
                for (move_sites.items) |site| {
                    if (site.mask == 0) continue;
                    const key = CallArg{ .stmt = site.stmt, .position = site.position };
                    try result.move_sites.put(gpa, key, .{ .root = local, .field_mask = site.mask, .part = site.part });
                    try undo.append(gpa, .{ .move_site = key });
                }
                if (is_param[candidate_index] and !entry.view and !projected and union_root == null) {
                    if (param_info.get(candidate_index)) |info| if (!info.ambiguous) {
                        const benefit_mask = taken_mask | feeding_move_mask | kept_death_mask;
                        benefit_ranges.clearRetainingCapacity();
                        for (pieces.items, 0..) |piece, index| {
                            if ((benefit_mask & (@as(u64, 1) << @intCast(index))) != 0) try benefit_ranges.append(gpa, piece);
                        }
                        const key: u32 = @intCast(info.proc * arc_sig.tracked_param_count + info.position);
                        _ = try addBenefitSlots(gpa, result.arena.allocator(), &param_benefit_slots, &undo, key, benefit_ranges.items);
                    };
                }
                for (death_sites.items) |site| {
                    const existing = result.field_deaths.get(site.point) orelse &.{};
                    const entries = try result.arena.allocator().alloc(Take, existing.len + 1);
                    @memcpy(entries[0..existing.len], existing);
                    entries[existing.len] = .{ .root = local, .field_mask = site.mask };
                    try result.field_deaths.put(gpa, site.point, entries);
                    try undo.append(gpa, .{ .field_death = site.point });
                }
            }

            // Publish the component's parameter benefits. Variant admission
            // consumes them exactly, without rescanning bodies or
            // reconstructing parameter identity from statements.
            for (scc_procs) |proc_index| {
                const proc_id: LIR.LirProcSpecId = @fromBackingInt(proc_index);
                const params = store.getLocalSpan(store.getProcSpecImmediate(proc_id).args);
                for (0..GuardedList.borrowLen(params)) |position| {
                    const bit = arc_sig.paramBit(position) orelse break;
                    const param = GuardedList.at(params, position);
                    if (result.owned_only_containers.contains(param)) {
                        result.owned_only_param_benefits[proc_index] |= bit;
                    }
                }
            }

            // Projected dismantles activate from the parameter that owns
            // their root, not from the borrowed projection binding itself.
            for (scc_candidates) |candidate_index| {
                const local: LIR.LocalId = @fromBackingInt(candidate_index);
                if (!result.owned_only_containers.contains(local)) continue;
                const root_index = result.owned_only_binding_roots.items[candidate_index].get() orelse continue;
                const source_info = param_info.get(root_index) orelse continue;
                if (source_info.ambiguous) continue;
                if (solution.isPinnedProc(@fromBackingInt(source_info.proc))) continue;
                if (component_of_proc[source_info.proc] != component) {
                    dismantleInvariant("ARC dismantle parameter benefit left its call-graph component");
                }
                result.owned_only_param_benefits[source_info.proc] |= arc_sig.paramBit(source_info.position).?;
            }

            // A boxed payload holds its union's unit from its read on where a
            // consuming operand or an owned return receives that unit through
            // it, or a container read out of it dismantles.
            held_payloads.clearRetainingCapacity();
            if (boxed_payloads.count() != 0) {
                for (scc_place_reads) |read_index| {
                    const stmt: LIR.CFStmtId = @fromBackingInt(all_place_reads.items[read_index].stmt);
                    if (shared_stmts.isSet(@backingInt(stmt))) continue;
                    const owner: LIR.LirProcSpecId = @fromBackingInt(stmt_proc[@backingInt(stmt)].get() orelse continue);
                    try holdConsumedPayload(gpa, store, solution, &analysis, owner, operand_benefits, rc_local, no_hold, borrow_child_heads, borrow_child_edges.items, &borrow_stack, &forest, forest_mark, stmt, &held_payloads);
                }
                try holdDismantledPayloads(gpa, solution, &analysis, &result, scc_candidates, no_hold, &held_payloads);
            }

            // A complete aggregate projection denotes the same ownership
            // place as its root: it can transfer that root's unit without
            // manufacturing a second one. Discover the component's places to
            // a fixpoint over complete projections and transparent aliases.
            // A projection that materializes as an alias of its committed
            // representative, and a committed reread, link as those aliases.
            place_edges.clearRetainingCapacity();
            component_place_keys.clearRetainingCapacity();
            for (scc_place_reads) |read_index| {
                const read = all_place_reads.items[read_index];
                const link = materializedPlaceLink(store, layouts, &analysis, solution, &result, &path_takes, projected_container, projected_stmt, &reread_aliases, read) orelse continue;
                try place_edges.add(gpa, link.source, .{
                    .source = link.source,
                    .target = link.target,
                    .kind = link.kind,
                });
            }

            // Seed only locals that can actually carry a unit: owned
            // bindings, proc or join parameters (which can be owned in an
            // emission), and borrowed pure aliases whose `unitLocalOf`
            // resolves to one of those roots. A borrowed payload local is
            // therefore reached only through its explicit complete-projection
            // edge.
            place_edges.finish();
            place_work.clearRetainingCapacity();
            var place_runs = place_edges.runs();
            while (place_runs.next()) |run| {
                const source_index = run.key;
                const source: LIR.LocalId = @fromBackingInt(source_index);
                const root = solution.unitLocalOf(source);
                const root_index = @backingInt(root);
                // A take binding holds the unit its take consumed, in the
                // emissions that take applies to, so a complete projection
                // of it denotes that unit.
                const root_can_own = !solution.isBorrowed(root) or
                    is_param[root_index] or
                    solution.isJoinParam(root) or
                    result.take_bindings[root_index] or
                    result.owned_only_binding_roots.items[root_index] != .none;
                if (!root_can_own) continue;
                try places.put(gpa, source_index, .{ .root = .some(root_index), .owner = .some(root_index), .projected = false });
                try component_place_keys.append(gpa, source_index);
                try place_work.append(gpa, source_index);
            }

            while (place_work.pop()) |source_index| {
                const source_origin = places.get(source_index) orelse continue;
                if (source_origin.root == .none) continue;
                const edges = place_edges.group(source_index);
                var edge_index = edges.len;
                while (edge_index > 0) {
                    edge_index -= 1;
                    const edge = edges[edge_index].item;
                    const target: LIR.LocalId = @fromBackingInt(edge.target);
                    // A join parameter is a cell with one definition per
                    // incoming edge, not an SSA value. Its edge-specific
                    // transfer is handled by join solving; one global place
                    // origin would incorrectly apply one edge's source to
                    // every arrival.
                    if (solution.isJoinParam(target)) {
                        continue;
                    }
                    if (edge.kind == .projection and !solution.isBorrowed(target)) {
                        continue;
                    }
                    // A held boxed payload receives the unit of the place it
                    // is read from at its read, in every emission where that
                    // place holds one. Any other is no part of the place: its
                    // consumers retain.
                    if (edge.kind == .projection and readsPayloadInBox(store, solution, @fromBackingInt(edge.kind.projection))) {
                        if (!held_payloads.contains(edge.target)) continue;
                        const holder = source_origin.owner.get() orelse continue;
                        try takeHeldPayload(gpa, solution, &result, &undo, holder, target, @fromBackingInt(edge.kind.projection));
                    }
                    // A take binding (owned-only ones included, in the
                    // emissions their take applies to) holds the field unit
                    // its take consumed, so it starts an ownership place of
                    // its own; the root's unit no longer includes that field.
                    const target_holds_unit = result.take_bindings[edge.target] or
                        result.owned_only_binding_roots.items[edge.target] != .none;
                    const arrival: PlaceOrigin = if (target_holds_unit)
                        .{ .root = source_origin.root, .owner = .some(edge.target), .projected = false }
                    else
                        .{
                            .root = source_origin.root,
                            .owner = source_origin.owner,
                            .projected = source_origin.projected or edge.kind == .projection,
                        };
                    const slot = try places.getOrPut(gpa, edge.target);
                    if (!slot.found_existing) {
                        slot.value_ptr.* = arrival;
                        try component_place_keys.append(gpa, edge.target);
                        try place_work.append(gpa, edge.target);
                    } else if (slot.value_ptr.root != .none and slot.value_ptr.root != arrival.root and
                        slot.value_ptr.owner != .none and slot.value_ptr.owner == arrival.owner and
                        (slot.value_ptr.root == slot.value_ptr.owner or arrival.root == arrival.owner))
                    {
                        // Both name the unit one take binding holds. It starts
                        // its place itself until the place it was read out of
                        // reaches it, which names the root for every place of
                        // that unit.
                        if (slot.value_ptr.root == slot.value_ptr.owner) {
                            slot.value_ptr.root = arrival.root;
                            slot.value_ptr.projected = slot.value_ptr.projected or arrival.projected;
                            try place_work.append(gpa, edge.target);
                        }
                    } else if (slot.value_ptr.root != .none and slot.value_ptr.root != arrival.root) {
                        slot.value_ptr.* = .{ .root = .none, .owner = .none, .projected = false };
                        try place_work.append(gpa, edge.target);
                    } else if (slot.value_ptr.root == arrival.root) {
                        if (slot.value_ptr.owner != .none and slot.value_ptr.owner != arrival.owner) {
                            slot.value_ptr.owner = .none;
                            slot.value_ptr.projected = false;
                            try place_work.append(gpa, edge.target);
                        } else if (slot.value_ptr.owner == arrival.owner and arrival.projected and !slot.value_ptr.projected) {
                            slot.value_ptr.projected = true;
                            try place_work.append(gpa, edge.target);
                        }
                    }
                }
            }

            // A container read out of a held boxed payload activates from the
            // parameter whose unit reaches that payload.
            if (held_payloads.count() != 0) {
                publishHeldPayloadBenefits(solution, &result, scc_candidates, &held_payloads, &param_info, component_of_proc, component);
            }

            // A complete projection can move its root's exact unit in an
            // owned parameter emission. Publish that mechanical capability to
            // variant admission just like an ordinary field dismantle; the
            // path solver remains responsible for proving whether the move is
            // legal at this particular read (including outcome-conditioned
            // restitution).
            for (place_edges.pairs.items) |pair| {
                const edge = pair.item;
                if (edge.kind != .projection) continue;
                if (solution.isBorrowed(@fromBackingInt(edge.target))) continue;
                const origin = places.get(edge.source) orelse continue;
                const origin_root = origin.root.get() orelse continue;
                const source_info = param_info.get(origin_root) orelse continue;
                if (source_info.ambiguous) continue;
                if (solution.isPinnedProc(@fromBackingInt(source_info.proc))) continue;
                if (component_of_proc[source_info.proc] != component) {
                    dismantleInvariant("ARC dismantle parameter benefit left its call-graph component");
                }
                result.owned_only_param_benefits[source_info.proc] |= arc_sig.paramBit(source_info.position).?;
            }

            // A leaf procedure's ordinary field dismantle makes its parameter
            // beneficial. Direct calls propagate that benefit through
            // complete places and plain forwarding, admitting owned parameter
            // variants all the way up a derived-encoder wrapper chain. Every
            // callee outside the component is already final.
            benefit_edges.clearRetainingCapacity();
            benefit_work.clearRetainingCapacity();
            for (scc_calls) |call_index| {
                const call = store.getCFStmtImmediate(@fromBackingInt(call_index)).assign_call;
                const args = store.getLocalSpan(call.args);
                for (0..@min(GuardedList.borrowLen(args), arc_sig.tracked_param_count)) |position| {
                    const arg = GuardedList.at(args, position);
                    const arg_index = @backingInt(arg);
                    const place_origin = places.get(arg_index);
                    const root_index: u32 = if (place_origin) |origin| origin.root.get() orelse continue else @backingInt(solution.unitLocalOf(arg));
                    const source_info = param_info.get(root_index) orelse continue;
                    if (source_info.ambiguous) continue;
                    if (solution.isPinnedProc(@fromBackingInt(source_info.proc))) continue;
                    if (component_of_proc[source_info.proc] != component) {
                        dismantleInvariant("ARC dismantle parameter benefit left its call-graph component");
                    }
                    const target_key: u32 = @intCast(@backingInt(call.proc) * arc_sig.tracked_param_count + position);
                    try benefit_edges.add(gpa, target_key, .{
                        .source = @intCast(source_info.proc * arc_sig.tracked_param_count + source_info.position),
                        .root = root_index,
                        .call = @fromBackingInt(call_index),
                        .position = @intCast(position),
                        .whole = if (place_origin) |origin| !origin.projected else true,
                    });
                }
            }
            benefit_edges.finish();
            var benefit_runs = benefit_edges.runs();
            while (benefit_runs.next()) |run| {
                const proc_index = run.key / arc_sig.tracked_param_count;
                const position = run.key % arc_sig.tracked_param_count;
                if (component_of_proc[proc_index] != component and
                    (result.owned_only_param_benefits[proc_index] & arc_sig.paramBit(position).?) != 0)
                {
                    try benefit_work.append(gpa, run.key);
                }
            }
            // Propagate each newly beneficial parameter exactly once. A
            // wrapper chain is therefore linear in its calls rather than one
            // full call-site scan per wrapper depth.
            for (scc_procs) |proc_index| {
                const mask = result.owned_only_param_benefits[proc_index];
                for (0..arc_sig.tracked_param_count) |position| {
                    if ((mask & arc_sig.paramBit(position).?) == 0) continue;
                    try benefit_work.append(gpa, @intCast(proc_index * arc_sig.tracked_param_count + position));
                }
            }
            // A call passes the benefit on only where it is its argument's
            // last use: an owned emission whose parameter's place is used
            // again after the call retains it there, so the callee's owned
            // variant receives a shared unit and the caller's owned variant
            // differs only in where it releases the parameter.
            edge_last_uses.clearRetainingCapacity();
            while (benefit_work.pop()) |target_key| {
                const edges = benefit_edges.group(target_key);
                var edge_index = edges.len;
                while (edge_index > 0) {
                    edge_index -= 1;
                    const edge = edges[edge_index].item;
                    const source_key = edge.source;
                    const source_proc_index = source_key / arc_sig.tracked_param_count;
                    const source_bit = arc_sig.paramBit(source_key % arc_sig.tracked_param_count).?;
                    if ((result.owned_only_param_benefits[source_proc_index] & source_bit) != 0) continue;
                    if (!try edgeIsLastUse(&edge_last_uses, gpa, store, solution, &result, rc_local, &forward_scratch, &places, edge, source_proc_index)) continue;
                    result.owned_only_param_benefits[source_proc_index] |= source_bit;
                    try benefit_work.append(gpa, source_key);
                }
            }
            // A parameter forwarded whole at its last use takes, in an
            // owned emission, what its callee position takes.
            while (true) {
                var grew = false;
                var slot_runs = benefit_edges.runs();
                while (slot_runs.next()) |run| {
                    const slots = param_benefit_slots.get(run.key) orelse continue;
                    for (benefit_edges.group(run.key)) |entry| {
                        const edge = entry.item;
                        if (!edge.whole) continue;
                        if (!try edgeIsLastUse(&edge_last_uses, gpa, store, solution, &result, rc_local, &forward_scratch, &places, edge, edge.source / arc_sig.tracked_param_count)) continue;
                        if (try addBenefitSlots(gpa, result.arena.allocator(), &param_benefit_slots, &undo, edge.source, slots)) grew = true;
                    }
                }
                if (!grew) break;
            }

            if (!recursive) break;
        }

        // Borrowed complete projections keep their place's owner as their
        // unit key. A take binding owns its place and is never a projection
        // of it, so it keeps its own unit. Owned projection targets instead
        // receive a solve-time move opportunity at the read itself; if
        // liveness says the owner survives, ARC retains exactly as before
        // and the target owns the retained unit independently.
        for (component_place_keys.items) |key| {
            const local: LIR.LocalId = @fromBackingInt(key);
            const owner = projectionUnitFrom(solution, &places, local) orelse continue;
            try result.projection_units.put(local, owner);
        }
        for (place_edges.pairs.items) |pair| {
            const edge = pair.item;
            if (edge.kind != .projection) continue;
            const target: LIR.LocalId = @fromBackingInt(edge.target);
            // Unlike a borrowed place origin, this move is attached to one
            // exact incoming read. An owned join cell can therefore receive
            // the unit on this edge without conflating its other definitions.
            if (solution.isBorrowed(target)) continue;
            const origin = places.get(edge.source) orelse continue;
            if (origin.root == .none) continue;
            const owner = origin.owner.get() orelse continue;
            try result.complete_takes.put(@fromBackingInt(edge.kind.projection), @fromBackingInt(owner));
        }

        // A borrowed parameter forwarded whole on every returning path is
        // owned by its base signature exactly like a totally taken one: the
        // borrowed base retains its unit at every forward. Callees are final
        // here, so a forward to a position owned by their signatures or
        // totally taken counts.
        for (scc_procs) |proc_index| {
            const proc_id: LIR.LirProcSpecId = @fromBackingInt(proc_index);
            if (solution.isPinnedProc(proc_id)) continue;
            const sig = solution.sigOf(proc_id);
            const params = store.getLocalSpan(store.getProcSpecImmediate(proc_id).args);
            for (0..@min(GuardedList.borrowLen(params), arc_sig.tracked_param_count)) |position| {
                const bit = arc_sig.paramBit(position).?;
                if ((component_totals[proc_index] & bit) != 0) continue;
                if (sig.paramMode(position) != .borrowed) continue;
                const param = GuardedList.at(params, position);
                if (!rc_local[@backingInt(param)]) continue;
                const info = param_info.get(@backingInt(param)) orelse continue;
                if (info.ambiguous) continue;
                if (try forwardsWholeOnEveryReturn(gpa, store, solution, &analysis, component_totals, borrow_child_heads, borrow_child_edges.items, &borrow_stack, &forest, forest_mark, &forward_scratch, proc_id, sig, param)) {
                    component_totals[proc_index] |= bit;
                }
            }
        }

        // The positions each procedure's base signature owns: its totals,
        // and an exported or module worker's owned-only field-take benefits,
        // except where it lends a borrowed return or holds a demand hole.
        for (scc_procs) |proc_index| {
            const proc: LIR.LirProcSpecId = @fromBackingInt(proc_index);
            const spec = store.getProcSpecImmediate(proc);
            var mask = component_totals[proc_index];
            if (spec.exported or spec.module_worker) mask |= result.owned_only_param_benefits[proc_index];
            component_totals[proc_index] = ownableBaseParams(store, layouts, solution, proc, mask);
        }

        // A tail call within the component whose argument does not outlive
        // frame replacement in its caller's base emission selects the
        // callee's mandatory owned variant, so that variant exists whenever
        // the caller does. A borrowed base would then serve only the
        // group's outside callers, saving each one a retain at entry, at the
        // cost of a second copy of a body that loops through the group. The
        // base signature owns such a position instead and the tail call
        // reaches the base. Owning a caller's parameter can end the borrowed
        // entry lifetime its own tail arguments rely on, so this runs to a
        // fixpoint; positions only ever become owned.
        // A position no refcounted slot of which is read needs only the
        // argument's bytes, so the frame it lives in can go first.
        read_summary.settleUnread(solution, scc_procs);
        for (scc_procs) |proc_index| {
            for (solution.tailCallsOfMut(@fromBackingInt(proc_index))) |*tail_call| {
                const callee = @backingInt(store.getCFStmtImmediate(tail_call.stmt).assign_call.proc);
                for (read_summary.entriesOf(callee)) |entry| {
                    if (!entry.reads_some) tail_call.bytes_only_params |= arc_sig.paramBit(entry.position).?;
                }
            }
        }
        var tail_owned_changed = true;
        while (tail_owned_changed) {
            tail_owned_changed = false;
            for (scc_procs) |proc_index| {
                const proc: LIR.LirProcSpecId = @fromBackingInt(proc_index);
                var caller_sig = solution.sigOf(proc);
                caller_sig.borrowed_params &= ~component_totals[proc_index];
                for (solution.tailCallsOf(proc)) |*tail_call| {
                    const call = store.getCFStmtImmediate(tail_call.stmt).assign_call;
                    if (solution.isPinnedProc(call.proc)) continue;
                    const callee_index = @backingInt(call.proc);
                    if (component_of_proc[callee_index] != component) {
                        dismantleInvariant("ARC recorded a recursive tail call between dismantle components");
                    }
                    const callee_sig = solution.sigOf(call.proc);
                    var forced: arc_sig.ParamMask = 0;
                    const args = store.getLocalSpan(call.args);
                    for (0..@min(GuardedList.borrowLen(args), arc_sig.tracked_param_count)) |position| {
                        const bit = arc_sig.paramBit(position).?;
                        if ((callee_sig.borrowed_params & ~component_totals[callee_index] & bit) == 0) continue;
                        if (tail_call.argumentOutlivesScc(position, caller_sig)) continue;
                        forced |= bit;
                    }
                    if (forced == 0) continue;
                    const owned = component_totals[callee_index] | ownableBaseParams(store, layouts, solution, call.proc, forced);
                    if (owned == component_totals[callee_index]) continue;
                    component_totals[callee_index] = owned;
                    tail_owned_changed = true;
                    if (callee_index == proc_index) caller_sig.borrowed_params &= ~owned;
                }
            }
        }

        // Publish the whole component together. A later component sees the
        // same owning call positions as an importer of a compiled object:
        // a projected argument can move its field, and an isolated helper
        // that only forwards its parameter need not borrow and retain it.
        for (scc_procs) |proc_index| {
            const proc: LIR.LirProcSpecId = @fromBackingInt(proc_index);
            const mask = component_totals[proc_index];
            component_totals[proc_index] = 0;
            if (mask != 0) solution.ownParams(proc, mask);
        }
        for (scc_procs) |proc_index| {
            const params = store.getLocalSpan(store.getProcSpecImmediate(@fromBackingInt(proc_index)).args);
            for (read_summary.entriesOf(proc_index)) |*entry| {
                const containers = if (entry.owns_consumed) &result.containers else &result.owned_only_containers;
                if (containers.get(GuardedList.at(params, entry.position))) |container| try entry.addContainer(gpa, container, 0);
            }
        }
        // A read of all a parameter holds can carry the parameter's unit into
        // a container of its own, which then takes and releases the pieces.
        arriving.clearRetainingCapacity();
        for (scc_candidates) |candidate_index| {
            const local: LIR.LocalId = @fromBackingInt(candidate_index);
            const def_stmt = projected_stmt[candidate_index].get() orelse continue;
            const param = result.complete_takes.get(@fromBackingInt(def_stmt)) orelse continue;
            const info = param_info.get(@backingInt(param)) orelse continue;
            if (info.ambiguous) continue;
            const entry = read_summary.entryOf(info.proc, info.position) orelse continue;
            const containers = if (entry.owns_consumed) &result.containers else &result.owned_only_containers;
            const container = containers.get(local) orelse continue;
            const slot_base = slotsReadFrom(store, layouts, projected_stmt, local, param) orelse {
                entry.readsAll();
                continue;
            };
            try entry.addContainer(gpa, container, slot_base);
            try arriving.append(gpa, .{ .local = local, .entry = entry, .slot_base = slot_base });
        }
        read_summary.publishComponent(store, solution, scc_procs);
        // An owned emission receives such a parameter without the slots its
        // procedure never reads, so it holds and releases only the others.
        for (scc_procs) |proc_index| {
            const params = store.getLocalSpan(store.getProcSpecImmediate(@fromBackingInt(proc_index)).args);
            for (read_summary.entriesOf(proc_index)) |*entry| {
                if (!try entry.leavesSlots(gpa, store, layouts, GuardedList.at(params, entry.position))) continue;
                const containers = if (entry.owns_consumed) &result.containers else &result.owned_only_containers;
                try dismantleArrivingParam(gpa, result.arena.allocator(), containers, store, layouts, GuardedList.at(params, entry.position), entry.mask);
            }
        }
        for (arriving.items) |carried| {
            const containers = if (carried.entry.owns_consumed) &result.containers else &result.owned_only_containers;
            try dismantleArrivingParam(gpa, result.arena.allocator(), containers, store, layouts, carried.local, carried.entry.mask >> @intCast(carried.slot_base));
        }
    }
    try read_summary.writeRows(gpa, store, layouts, solution);
    // Materialize only equivalences whose representative holds a committed
    // take. Lookup-only projections retain their original LIR and ownership
    // schedule.
    for (projected_container, 0..) |maybe_representative, local_index| {
        const representative = maybe_representative.get() orelse continue;
        if (representative == local_index) continue;
        const representative_local: LIR.LocalId = @fromBackingInt(representative);
        if (!representativeHoldsTake(store, layouts, &analysis, &result, &path_takes, representative_local)) continue;
        // The deferred reads of this alias were settled against this exact
        // commitment. A representative's own plan is one only a candidate
        // solved in dependency order can hold; an access-path mark is checked
        // against every earlier settlement when it is set.
        if (!path_takes.isMarked(representative) and order_marks[representative] != .ordered) {
            dismantleInvariant("ARC dismantle materialized an alias of a representative that was never solved");
        }
        const stmt_index = projected_stmt[local_index].get() orelse continue;
        const stmt = store.getCFStmtPtr(@fromBackingInt(stmt_index));
        if (stmt.* != .assign_ref) dismantleInvariant("projected alias definition stopped being a reference read");
        stmt.assign_ref.op = .local(representative_local);
        try result.projection_aliases.put(@fromBackingInt(@intCast(@as(u32, @intCast(local_index)))), representative_local);
    }
    // A committed reread reads the value its representative's take holds.
    for (reread_aliases.keys(), reread_aliases.values()) |stmt_index, alias| {
        const stmt = store.getCFStmtPtr(@fromBackingInt(stmt_index));
        if (stmt.* != .assign_ref or stmt.assign_ref.target != alias.target or stmt.assign_ref.op.kind != .field) {
            dismantleInvariant("reread alias definition stopped being a field read");
        }
        stmt.assign_ref.op = .local(alias.representative);
        // A borrowed reread, which is bound once, borrows through its
        // representative from now on.
        if (solution.isBorrowed(alias.target)) {
            try result.projection_aliases.put(alias.target, alias.representative);
        }
    }
    // Publish the views of committed containers. A tag union's container is
    // keyed by the union, whose payload view numbers the slots. A struct view
    // and a tag union view alike copy their container's representation, and
    // a tag union view read only for its discriminant may copy a slot its
    // container already gave away, so either can need a representation shell.
    for (analysis.state, 0..) |state, local_index| {
        if (state != .view) continue;
        const root_index = analysis.alias_root.get(local_index);
        const key: LIR.LocalId = @fromBackingInt(analysis.view_root.items[root_index].get() orelse root_index);
        const container = result.containers.get(key) orelse result.owned_only_containers.get(key) orelse continue;
        // The slots of a tag union's payload start past those of the variants
        // before it. A variant the union keeps whole numbers no slots.
        const variant_base: u32 = if (container.payload_views.len == 0)
            0
        else if (container.payloadOf(@fromBackingInt(root_index))) |payload|
            payload.slot_base
        else
            continue;
        // Takes nested in a view's take apply in exactly its emissions, so
        // the innermost view whose definition is a take decides them all.
        const head = analysis.view_head.get(local_index);
        var holder: ?u32 = head;
        while (holder) |view| {
            if (result.take_bindings[view] or result.owned_only_binding_roots.items[view] != .none) break;
            holder = analysis.view_parent.get(view).get();
        }
        // A view whose definition takes its slots in every emission holds
        // them itself.
        if (holder == head and result.take_bindings[head]) continue;
        try result.views.put(@fromBackingInt(@intCast(@as(u32, @intCast(local_index)))), .{
            .root = key,
            .base = variant_base + analysis.view_base[local_index],
            .holder = if (holder) |view| @fromBackingInt(@intCast(view)) else null,
            .holder_base = if (holder) |view| variant_base + analysis.view_base[view] else 0,
            .is_holder = holder == head,
        });
    }
    out.* = result;
}

test "a record covers only records its fields hold" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(gpa, .u64);
    defer layouts.deinit();
    const list = try layouts.insertList(.u64);
    const pair = try layouts.putStructFields(&.{ .{ .index = 0, .layout = list }, .{ .index = 1, .layout = list } });
    const outer = try layouts.putStructFields(&.{ .{ .index = 0, .layout = pair }, .{ .index = 1, .layout = .u64 } });
    const dynamic = try layouts.dynamicLayout();
    // A record whose only counted field is another one, and an open tag union,
    // whose payload has the union's own layout.
    for ([_]struct { layout_mod.Idx, layout_mod.Idx }{ .{ outer, pair }, .{ dynamic, dynamic } }) |shape| {
        const first_local = store.localCount();
        const is_open = shape[0] == dynamic;
        const desc = try store.addLocal(.{ .layout_idx = .opaque_ptr });
        const source = try store.addLocal(.{ .layout_idx = shape[0], .dyn = if (is_open) .{ .desc = desc, .storage = .param } else null });
        const held = try store.addLocal(.{ .layout_idx = shape[1], .dyn = if (is_open) .{ .desc = desc, .storage = .frame } else null });
        const seen = try store.addLocal(.{ .layout_idx = .u64 });
        const done = try store.addCFStmt(.{ .expect = .{
            .condition = held,
            .next = try store.addCFStmt(.{ .assign_literal = .{
                .target = seen,
                .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
                .next = try store.addCFStmt(.{ .ret = .{ .value = seen } }, .test_fixture),
            } }, .test_fixture),
        } }, .test_fixture);
        const body = try store.addCFStmt(.{ .assign_ref = .{
            .target = held,
            .op = if (is_open) .tagPayload(source, 0, 1, 1) else .field(source, 0),
            .next = done,
        } }, .test_fixture);
        _ = try store.addProcSpec(.{
            .identity = LIR.ProcIdentity.forTest(@intCast(store.procSpecCount())),
            .name = store.freshSyntheticSymbol(),
            .args = try store.addLocalSpan(&.{ desc, source }),
            .frame_locals = try store.addLocalSpan(&.{ desc, source, held, seen }),
            .body = .some(body),
            .ret_layout = .u64,
        }, .none);
        const rc = try gpa.alloc(bool, store.localCount());
        defer gpa.free(rc);
        for (rc, 0..) |*is_rc, index| is_rc.* = layouts.layoutContainsRefcounted(layouts.getLayout(store.getLocal(@fromBackingInt(@intCast(index))).layout_idx));
        std.debug.assert(store.localCount() == first_local + 4);
        var solution = try arc_solve.solve(gpa, &store, &layouts, rc, &.{}, true);
        defer solution.deinit();
        try std.testing.expect(solution.isBorrowed(held));
        try std.testing.expectEqual(if (is_open) held else source, coveredRecord(&store, &layouts, &solution, held));
    }
}

//! Per-region excerpts of dev-backend machine code.
//!
//! The code generator emits one buffer for a whole program, but it keeps every
//! reference from that buffer into itself symbolic until a final patch pass
//! and logs each range it emits with its producer (`LirCodeGen.CodeRegion`,
//! `LirCodeGen.CodeRef`). An excerpt is one such range lifted out of the
//! buffer: its bytes, set-local references (region index plus delta), stable
//! references to not-yet-emitted producers, named relocations, source lines,
//! and frame metadata. Procedures and refcount helpers are named by content
//! (`ProcIdentity`, `roc__rc_*`), so an excerpt set from one program can be
//! placed into another program's buffer with `append`, then resolved after
//! all required producers have landed. `assemble` performs both steps.
//! Source-file indices are in the set's own file domain: `Set.source_files`
//! names each index by its module's content identity. A session's fragments
//! carry no table: they all index the session's one source-file table, and
//! session appends keep their indices as they are. `splice` binds a set's
//! indices to the receiving program's table, omitting the lines of module
//! versions that program does not have.
//!
//! `verifyRoundTrip` is the gate for the format: a program assembled from its
//! own excerpts must produce the same bytes, relocations, and unwind records
//! as compiling it directly, or the same excerpts when the image holds branch
//! islands, which belong to a placement.

const std = @import("std");
const collections = @import("collections");
const base = @import("base");
const Sha256 = base.Sha256;
const recursive_digest = base.recursive_digest;
const lir = @import("lir");
const layout = @import("layout");
const RelocationMod = @import("Relocation.zig");
const LirCodeGenMod = @import("LirCodeGen.zig");
const abiOf = @import("isa.zig").abiOf;
const RocTarget = @import("roc_target").RocTarget;
const SymbolTable = @import("SymbolTable.zig");
const eh_frame = @import("object/eh_frame.zig");

/// Whether a symbol's name means the same thing in every program.
pub const SymbolScope = SymbolTable.Scope;

const Allocator = std.mem.Allocator;
const IndexedRelocation = RelocationMod.IndexedRelocation;

/// Producer-selected encoding: call, address, or jump (the `B` ending an
/// AArch64 frame-replacing call).
pub const Form = enum { call, addr, jump };

fn codeRefForm(form: Form) LirCodeGenMod.SymbolicRefForm {
    return switch (form) {
        .call => .call,
        .addr => .addr,
        .jump => .jump,
    };
}

/// A producer-identified target whose code need not have been emitted yet.
pub const SymbolicReference = struct {
    /// A cache component binds its own optional definition explicitly. Appended
    /// components may contain other versions of the same site-named procedure.
    binding: union(enum) { unresolved, absent, local: u32 } = .unresolved,
    site: u32,
    form: Form,
    /// A producer-reserved in-body veneer, still repatched by final placement.
    veneer: ?u32 = null,
    target: union(enum) {
        proc: lir.ProcIdentity,
        rc_helper: []const u8,
    },
};

/// Region-relative offsets, preserving producer order even at equal offsets.
/// SourceLoc.file belongs to the originating LIR source-file table.
pub const LineEntry = LirCodeGenMod.LineEntry;

/// Region-relative failure sites (`LirCodeGen.FailureSite`).
pub const FailureSite = LirCodeGenMod.FailureSite;

/// A reference from an excerpt's bytes to a location inside another excerpt.
pub const Reference = struct {
    /// Offset of the CALL/BL or ADR/LEA instruction within the excerpt.
    site: u32,
    form: Form,
    /// Index of the target excerpt within the set.
    target: u32,
    /// Offset within the target excerpt the reference resolves to.
    delta: u32,
    /// A producer-reserved in-body veneer, still repatched by final placement.
    veneer: collections.OptionalU32 = .none,
};

comptime {
    std.debug.assert(@sizeOf(Reference) == 20);
}

/// A relocation against a named symbol, with its offset relative to the excerpt.
pub const NamedRelocation = struct {
    offset: u32,
    name: []const u8,
    /// Whether `name` means the same thing in another program; declared by
    /// the code that made the reference.
    scope: SymbolScope,
    kind: union(enum) {
        function: RelocationMod.FunctionRelocationKind,
        data: RelocationMod.DataRelocationKind,
    },
};

/// Frame metadata of a procedure-shaped excerpt, re-recorded as an unwind
/// entry wherever the excerpt lands.
pub const Frame = struct {
    prologue_size: u32,
    stack_alloc: u32,
    frame_size: u32,
    callee_saved_mask: u32,
    epilogue_offset: u32,
    uses_frame_pointer: bool,
    /// Frame-state changes at instruction boundaries, by offset from the
    /// function's first byte, in increasing offset order.
    marks: []const eh_frame.FrameMark,

    /// Whether two frames describe the same frame metadata, comparing their
    /// marks by content.
    pub fn eql(self: Frame, other: Frame) bool {
        if (self.prologue_size != other.prologue_size or
            self.stack_alloc != other.stack_alloc or
            self.frame_size != other.frame_size or
            self.callee_saved_mask != other.callee_saved_mask or
            self.epilogue_offset != other.epilogue_offset or
            self.uses_frame_pointer != other.uses_frame_pointer or
            self.marks.len != other.marks.len) return false;
        for (self.marks, other.marks) |left, right| {
            if (!std.meta.eql(left, right)) return false;
        }
        return true;
    }
};

/// What an excerpt holds. Procedures and helpers are named by
/// content; the rest are program-local ranges that only ever travel with
/// their own program.
pub const Kind = union(enum) {
    proc: lir.ProcIdentity,
    /// Symbol name of the helper (`roc__rc_*`).
    rc_helper: []const u8,
    /// A platform entrypoint wrapper, by the symbol it is exported under.
    entrypoint: []const u8,
    message_pool_run,
    /// Never lifted as a standalone excerpt: islands belong to placement.
    /// Reserved in-body island bytes travel with their owning procedure and
    /// are repatched there. The tag preserves pack numbering.
    branch_island,
};

/// A static datum the excerpt's relocations name and its program
/// defined: carried so a program that lacks it can define it.
pub const DataItem = struct {
    /// Immutable backing retained by every set carrying this datum. Null for
    /// data owned directly by a set or borrowed from an external producer.
    owner: ?*DataOwner = null,
    /// The catalog whose lifetime keeps `bytes` alive. A copy of the item's
    /// metadata shares the bytes and retains this owner rather than copying
    /// them. Null when `bytes` belong to whoever holds the item, so a copy
    /// takes bytes of its own.
    payload_owner: ?*DataOwner = null,
    name: []const u8,
    bytes: []const u8,
    alignment: u32,
    symbol_offset: u32,
    /// Pointers inside `bytes` to other symbols: constants, literal
    /// backings, procedures, or refcount helpers.
    relocations: []const DataRelocation = &.{},
    /// `name` is the producing program's own name for an internal constant
    /// (`roc__d{N}`, `roc__d{N}_{k}`), which another program
    /// can give to a different constant. A pack names such a datum by
    /// content instead; see `ContentNames`.
    program_local_name: bool = false,
    /// A stored constant's image, named by its digest
    /// (`lir.Program.StaticDataExport.pool_image`): a unit image leaves it to
    /// the constant pool and imports it (design.md "Constant Pool").
    pool_image: bool = false,
    /// The datum's address identifies it among its program's constants
    /// (`lir.Program.StaticDataExport.distinct`), so its content name digests
    /// that identity too.
    distinct: ?lir.Program.DistinctConstantId = null,
};

/// The content name a unit's data has a `distinct` constant under.
pub const DistinctDatum = struct { id: lir.Program.DistinctConstantId, name: []const u8 };

/// Immutable catalog storage, shared by worker fragments and assembled sets.
/// Only the reference count changes after the catalog is published.
pub const DataOwner = struct {
    allocator: Allocator,
    arena: collections.SingleThreadArena,
    references: std.atomic.Value(usize) = .init(1),
    /// The other owners whose storage holds payload bytes this catalog's
    /// items share, each retained once while this catalog lives.
    payload_owners: []const *DataOwner = &.{},
    /// Storage outside the arena that this owner keeps alive, released with
    /// it: the exports a keeper (`initKeeper`) holds for catalogs that
    /// borrow their payload bytes.
    kept: ?Kept = null,

    pub const Kept = struct {
        context: *anyopaque,
        release: *const fn (context: *anyopaque) void,
    };

    /// An owner holding nothing but `kept`, which it releases with its last
    /// reference. The caller holds the first reference.
    pub fn initKeeper(allocator: Allocator, kept: Kept) Allocator.Error!*DataOwner {
        const owner = try allocator.create(DataOwner);
        owner.* = .{ .allocator = allocator, .arena = collections.SingleThreadArena.init(allocator), .kept = kept };
        return owner;
    }

    fn retain(self: *DataOwner) void {
        _ = self.references.fetchAdd(1, .monotonic);
    }

    pub fn release(self: *DataOwner) void {
        if (self.references.fetchSub(1, .acq_rel) != 1) return;
        // The list lives in the arena, so it is released first.
        for (self.payload_owners) |owner| owner.release();
        self.arena.deinit();
        if (self.kept) |kept| kept.release(kept.context);
        self.allocator.destroy(self);
    }
};

/// The distinct payload owners `items` share, and `also` when given, each
/// retained once for the caller, which releases them with `releaseOwners`.
pub fn retainPayloadOwners(a: Allocator, items: []const DataItem, also: ?*DataOwner) Allocator.Error![]const *DataOwner {
    var owners = std.AutoArrayHashMapUnmanaged(*DataOwner, void).empty;
    defer owners.deinit(a);
    if (also) |owner| try owners.put(a, owner, {});
    for (items) |item| if (item.payload_owner) |owner| try owners.put(a, owner, {});
    const retained = try a.dupe(*DataOwner, owners.keys());
    for (retained) |owner| owner.retain();
    return retained;
}

/// Release owners `retainPayloadOwners` retained.
pub fn releaseOwners(owners: []const *DataOwner) void {
    for (owners) |owner| owner.release();
}

/// One pointer-sized relocation inside a data item.
pub const DataRelocation = struct {
    offset: u32,
    name: []const u8,
    addend: i64,
    /// The target is code (a procedure or refcount helper) rather than data.
    function: bool,
    /// Exact external binding supplied by the linking image, not carried data.
    external: bool = false,
};

/// Prefix of a datum named by content, the same wherever it lands.
pub const content_data_prefix = lir.Program.content_data_symbol_prefix;

/// One lifted region of machine code.
pub const Excerpt = struct {
    kind: Kind,
    code: []const u8,
    /// Offset within `code` that references to this excerpt resolve to.
    entry: u32,
    frame: ?Frame,
    refs: []const Reference,
    symbolic_refs: []const SymbolicReference = &.{},
    lines: []const LineEntry = &.{},
    failure_sites: []const FailureSite = &.{},
    relocations: []const NamedRelocation,
    data: []const DataItem,
    data_graph: ?DataGraphView = null,
    /// The source location a procedure's debug entry names: its procedure's
    /// location (`LirStore.procLoc`) in the set's source-file domain, the
    /// same wherever the procedure lands. `none` for every other kind.
    loc: base.SourceLoc = .none,
    /// The source name a procedure's debug entry reports
    /// (`LirStore.procDebugName`), the same wherever the procedure lands.
    /// Empty for a compiler-generated procedure and for every other kind.
    name: []const u8 = "",
};

/// An ordered set of excerpts covering one code buffer. Order is emission
/// order, which `assemble` reproduces.
pub const Set = struct {
    arena: collections.SingleThreadArena,
    excerpts: []const Excerpt,
    /// The module content identity of each source-file index the excerpts'
    /// lines use (`LirStore.sourceFileModuleIdentity`).
    source_files: []const [32]u8 = &.{},
    owners: []const *DataOwner = &.{},

    /// Allocate the owner list before transferring the arena to a result.
    /// No retain happens until the last fallible allocation has succeeded.
    pub fn retainOwners(a: Allocator, excerpts: []const Excerpt) Allocator.Error![]const *DataOwner {
        var owners = std.AutoHashMap(*DataOwner, void).init(a);
        defer owners.deinit();
        for (excerpts) |excerpt| {
            if (excerpt.data_graph) |graph| try owners.put(graph.graph.owner, {});
            for (excerpt.data) |item| {
                if (item.owner) |owner| try owners.put(owner, {});
                if (item.payload_owner) |owner| try owners.put(owner, {});
            }
        }
        const retained = try a.alloc(*DataOwner, owners.count());
        var it = owners.keyIterator();
        var i: usize = 0;
        while (it.next()) |owner| : (i += 1) retained[i] = owner.*;
        for (retained) |owner| owner.retain();
        return retained;
    }

    pub fn deinit(self: *Set) void {
        for (self.owners) |owner| owner.release();
        self.arena.deinit();
    }

    /// Resolve within the producer's explicit binding domain.
    pub fn symbolicDefinition(self: *const Set, ref: SymbolicReference) ?u32 {
        return switch (ref.binding) {
            .unresolved => self.definitionOf(ref.target),
            .absent => null,
            .local => |index| index,
        };
    }

    /// The index of the excerpt defining `target`, a symbolic reference's
    /// target, or null when this set does not define it.
    pub fn definitionOf(self: *const Set, target: @FieldType(SymbolicReference, "target")) ?u32 {
        for (self.excerpts, 0..) |candidate, candidate_index| {
            const matches = switch (target) {
                .proc => |identity| candidate.kind == .proc and std.meta.eql(identity, candidate.kind.proc),
                .rc_helper => |name| candidate.kind == .rc_helper and std.mem.eql(u8, name, candidate.kind.rc_helper),
            };
            if (matches) return @intCast(candidate_index);
        }
        return null;
    }
};

/// A fragment owns its requirement list in the same arena as its excerpts.
pub const Fragment = struct {
    set: Set,
    required_helpers: []const u64,
    context_dependencies: LirCodeGenMod.FragmentContextDependencies,

    pub fn clone(self: *const Fragment, allocator: Allocator) Allocator.Error!Fragment {
        var set = try copySet(allocator, &self.set);
        errdefer set.deinit();
        const required_helpers = try set.arena.allocator().dupe(u64, self.required_helpers);
        return .{
            .set = set,
            .required_helpers = required_helpers,
            .context_dependencies = self.context_dependencies,
        };
    }

    pub fn deinit(self: *Fragment) void {
        self.set.deinit();
    }
};

/// Emit one body against the producer's LIR metadata, then sever all workspace
/// ownership. No other procedure or helper body is needed to extract this set.
pub fn compileProcFragment(
    comptime CG: type,
    allocator: Allocator,
    codegen: *CG,
    proc_id: lir.LIR.LirProcSpecId,
    proc_specs: []const lir.LIR.LirProcSpec,
    layout_store: *const layout.Store,
    string_exports: []const lir.Program.StaticDataExport,
    constant_exports: []const lir.Program.StaticDataExport,
) (CG.GenerateError || ExtractError)!Fragment {
    try codegen.emitProcFragment(proc_id);
    return captureFragment(CG, allocator, codegen, proc_specs, layout_store, string_exports, constant_exports);
}

fn captureFragment(
    comptime CG: type,
    allocator: Allocator,
    codegen: *CG,
    proc_specs: []const lir.LIR.LirProcSpec,
    layout_store: *const layout.Store,
    string_exports: []const lir.Program.StaticDataExport,
    constant_exports: []const lir.Program.StaticDataExport,
) ExtractError!Fragment {
    var prepared = try PreparedData.init(allocator, string_exports, constant_exports, .copy, &.{});
    defer prepared.deinit();
    return captureFragmentPrepared(CG, allocator, codegen, proc_specs, layout_store, &prepared);
}

/// Emit a procedure using the coordinator's shared immutable data catalog.
pub fn compileProcFragmentPrepared(
    comptime CG: type,
    allocator: Allocator,
    codegen: *CG,
    proc_id: lir.LIR.LirProcSpecId,
    proc_specs: []const lir.LIR.LirProcSpec,
    layout_store: *const layout.Store,
    prepared: *const PreparedData,
) (CG.GenerateError || ExtractError)!Fragment {
    try codegen.emitProcFragment(proc_id);
    return captureFragmentPrepared(CG, allocator, codegen, proc_specs, layout_store, prepared);
}

/// Emit a helper using the coordinator's shared immutable data catalog.
pub fn compileRcHelperFragmentPrepared(
    comptime CG: type,
    allocator: Allocator,
    codegen: *CG,
    key: u64,
    proc_specs: []const lir.LIR.LirProcSpec,
    layout_store: *const layout.Store,
    prepared: *const PreparedData,
) (CG.GenerateError || ExtractError)!Fragment {
    try codegen.emitRcHelperFragment(key);
    return captureFragmentPrepared(CG, allocator, codegen, proc_specs, layout_store, prepared);
}

/// Lift the fragment `codegen` just emitted out against the coordinator's
/// shared immutable data catalog.
pub fn captureFragmentPrepared(
    comptime CG: type,
    allocator: Allocator,
    codegen: *CG,
    proc_specs: []const lir.LIR.LirProcSpec,
    layout_store: *const layout.Store,
    prepared: *const PreparedData,
) ExtractError!Fragment {
    var set = try extractPrepared(CG, allocator, codegen, proc_specs, layout_store, prepared);
    errdefer set.deinit();
    const required_helpers = try codegen.getRequiredRcHelpers(set.arena.allocator());
    return .{
        .set = set,
        .required_helpers = required_helpers,
        .context_dependencies = codegen.getFragmentContextDependencies(),
    };
}

fn cloneData(a: Allocator, item: DataItem) Allocator.Error!DataItem {
    if (item.owner != null) return item;
    return copyData(a, item);
}

/// Sever metadata ownership when constructing a new immutable catalog. The
/// payload bytes stay shared with their `payload_owner`, which the holder of
/// the copy retains; bytes with no payload owner are copied.
fn copyData(a: Allocator, item: DataItem) Allocator.Error!DataItem {
    const relocations = try a.dupe(DataRelocation, item.relocations);
    var copier = NameCopier{};
    for (relocations) |*relocation| relocation.name = try copier.copy(a, relocation.name);
    return .{
        .payload_owner = item.payload_owner,
        .name = try a.dupe(u8, item.name),
        .bytes = try payloadFor(a, item),
        .alignment = item.alignment,
        .symbol_offset = item.symbol_offset,
        .relocations = relocations,
        .program_local_name = item.program_local_name,
        .pool_image = item.pool_image,
        .distinct = item.distinct,
    };
}

/// The payload bytes a copy of `item` made in `a` holds: the item's own
/// bytes when a payload owner keeps them alive, else a copy in `a`.
fn payloadFor(a: Allocator, item: DataItem) Allocator.Error![]const u8 {
    if (item.payload_owner != null) return item.bytes;
    return try a.dupe(u8, item.bytes);
}

fn exportPayloadBytes(a: Allocator, payload: PreparedData.ExportPayload, bytes: []const u8) Allocator.Error![]const u8 {
    return switch (payload) {
        .copy => try a.dupe(u8, bytes),
        .borrow => bytes,
    };
}

/// Copies relocation target names into an allocator, once for each run of
/// relocations in a row that name the same symbol, which share the copy: a
/// list of copies of one value names it once per item.
const NameCopier = struct {
    source: ?[]const u8 = null,
    copied: []const u8 = &.{},

    fn copy(self: *NameCopier, a: Allocator, name: []const u8) Allocator.Error![]const u8 {
        if (self.source) |source| if (std.mem.eql(u8, source, name)) return self.copied;
        self.copied = try a.dupe(u8, name);
        self.source = name;
        return self.copied;
    }
};

/// Copies every excerpt from `sets` into one owned set, with each distinct source file listed once.
pub fn combine(allocator: Allocator, sets: []const *const Set) Allocator.Error!Set {
    var arena = collections.SingleThreadArena.init(allocator);
    errdefer arena.deinit();
    const a = arena.allocator();
    var excerpts = std.ArrayList(Excerpt).empty;
    var source_files = std.ArrayList([32]u8).empty;
    for (sets) |set| {
        const file_map = try a.alloc(u32, set.source_files.len);
        for (set.source_files, file_map) |identity, *mapped| {
            mapped.* = for (source_files.items, 0..) |existing, index| {
                if (std.mem.eql(u8, &existing, &identity)) break @intCast(index);
            } else index: {
                try source_files.append(a, identity);
                break :index @intCast(source_files.items.len - 1);
            };
        }
        try copyExcerpts(a, &excerpts, set, file_map);
    }
    const owned = try excerpts.toOwnedSlice(a);
    const owned_source_files = try source_files.toOwnedSlice(a);
    const retained = try Set.retainOwners(arena.allocator(), owned);
    return .{ .arena = arena, .excerpts = owned, .source_files = owned_source_files, .owners = retained };
}

/// Copy sets compiled from programs of one Solved program, which name a
/// procedure or refcount helper only by the code they hold, into
/// one ownership domain with one copy of each: a later set's copy of one is
/// dropped, and references to it resolve to the first copy. The sets share
/// one source-file table, as programs of one Solved program do.
pub fn combineDistinct(allocator: Allocator, sets: []const *const Set) Allocator.Error!Set {
    return combineDistinctNamed(allocator, sets, true, null);
}

/// `combineDistinct` for the one set of a unit's excerpts, reporting the
/// content name of each `distinct` constant they carry.
pub fn combineUnit(allocator: Allocator, set: *const Set, distinct_data: *DistinctData) Allocator.Error!Set {
    return combineDistinctNamed(allocator, &.{set}, true, distinct_data);
}

/// Collects the names of a unit's `distinct` constants, each once.
pub const DistinctData = struct {
    /// Owns the collected names.
    arena: Allocator,
    names: collections.DenseMapUnmanaged(lir.Program.DistinctConstantId, []const u8) = .empty,

    /// Collect the `distinct` constants `names` gave content names.
    pub fn collect(self: *DistinctData, names: *const ContentNames) Allocator.Error!void {
        var items = names.items.valueIterator();
        while (items.next()) |item| {
            const id = item.distinct orelse continue;
            if (self.names.contains(id)) continue;
            try self.names.put(self.arena, id, try self.arena.dupe(u8, names.of(item.name)));
        }
    }

    /// The collected names, owned by `arena`.
    pub fn toOwnedSlice(self: *const DistinctData) Allocator.Error![]const DistinctDatum {
        const data = try self.arena.alloc(DistinctDatum, self.names.count());
        var names = self.names.constIterator();
        for (data) |*datum| {
            const entry = names.next() orelse unreachable; // `data` has the map's count
            datum.* = .{ .id = entry.key_ptr.*, .name = entry.value_ptr.* };
        }
        return data;
    }
};

/// `combineDistinct` for sets whose constants are already named by content:
/// one definition per procedure and helper, with no renaming.
pub fn distinct(allocator: Allocator, set: *const Set) Allocator.Error!Set {
    return combineDistinctNamed(allocator, &.{set}, false, null);
}

fn combineDistinctNamed(allocator: Allocator, sets: []const *const Set, rename: bool, distinct_data: ?*DistinctData) Allocator.Error!Set {
    const source_files: []const [32]u8 = if (sets.len == 0) &.{} else sets[0].source_files;
    if (@import("builtin").mode == .debug) for (sets) |set| {
        if (set.source_files.len != source_files.len) base.invariant("{s}", .{"combined excerpt sets index different source-file tables"});
        for (set.source_files, source_files) |left, right| {
            if (!std.mem.eql(u8, &left, &right)) base.invariant("{s}", .{"combined excerpt sets index different source-file tables"});
        }
    };
    var arena = collections.SingleThreadArena.init(allocator);
    errdefer arena.deinit();
    const a = arena.allocator();
    const Named = union(enum) { proc: lir.ProcIdentity, helper: []const u8 };
    const NamedContext = struct {
        pub fn hash(_: @This(), key: Named) u64 {
            var hasher = std.hash.Wyhash.init(0);
            switch (key) {
                .proc => |identity| {
                    hasher.update("p");
                    hasher.update(&identity.bytes);
                },
                .helper => |name| {
                    hasher.update("h");
                    hasher.update(name);
                },
            }
            return hasher.final();
        }
        pub fn eql(_: @This(), left: Named, right: Named) bool {
            return switch (left) {
                .proc => |identity| right == .proc and std.meta.eql(identity, right.proc),
                .helper => |name| right == .helper and std.mem.eql(u8, name, right.helper),
            };
        }
    };
    var placed = std.HashMap(Named, u32, NamedContext, std.hash_map.default_max_load_percentage).init(allocator);
    defer placed.deinit();
    // Where each set's excerpts land, and which of them are copied.
    const maps = try allocator.alloc([]u32, sets.len);
    var mapped: usize = 0;
    defer {
        for (maps[0..mapped]) |map| allocator.free(map);
        allocator.free(maps);
    }
    const kept = try allocator.alloc([]bool, sets.len);
    var kept_count: usize = 0;
    defer {
        for (kept[0..kept_count]) |flags| allocator.free(flags);
        allocator.free(kept);
    }
    var next: u32 = 0;
    for (sets, maps, kept) |set, *map, *flags| {
        map.* = try allocator.alloc(u32, set.excerpts.len);
        mapped += 1;
        flags.* = try allocator.alloc(bool, set.excerpts.len);
        kept_count += 1;
        for (set.excerpts, map.*, flags.*) |excerpt, *index, *keep| {
            const named: ?Named = switch (excerpt.kind) {
                .proc => |identity| .{ .proc = identity },
                .rc_helper => |name| .{ .helper = name },
                .entrypoint, .message_pool_run, .branch_island => null,
            };
            if (named) |key| {
                const gop = try placed.getOrPut(key);
                if (gop.found_existing) {
                    index.* = gop.value_ptr.*;
                    keep.* = false;
                    continue;
                }
                gop.value_ptr.* = next;
            }
            index.* = next;
            keep.* = true;
            next += 1;
        }
    }
    var excerpts = try std.ArrayList(Excerpt).initCapacity(a, next);
    var renamed_graphs = std.ArrayList(PreparedData).empty;
    defer {
        for (renamed_graphs.items) |*graph| graph.deinit();
        renamed_graphs.deinit(allocator);
    }
    try renamed_graphs.ensureTotalCapacity(allocator, sets.len);
    for (sets, maps, kept) |set, map, flags| {
        // A constant's program-local name belongs to the program that made
        // the set, and another set's program can give the same name to a
        // different constant, so each set names its constants by content
        // before the sets meet.
        var names = try ContentNames.init(allocator, set);
        defer names.deinit();
        if (distinct_data) |data| try data.collect(&names);
        const shared = rename and for (set.excerpts) |excerpt| {
            if (excerpt.data_graph != null) break true;
        } else false;
        const renamed_graph: ?*const PreparedData = if (shared) graph: {
            var items = std.ArrayList(DataItem).empty;
            defer items.deinit(allocator);
            var iterator = names.items.valueIterator();
            while (iterator.next()) |item| try items.append(allocator, try renamedData(a, item.*, &names));
            renamed_graphs.appendAssumeCapacity(try PreparedData.init(allocator, &.{}, &.{}, .copy, items.items));
            break :graph &renamed_graphs.items[renamed_graphs.items.len - 1];
        } else null;
        for (set.excerpts, flags) |source, keep| {
            if (!keep) continue;
            const first: u32 = @intCast(excerpts.items.len);
            try copyExcerpts(a, &excerpts, &.{ .arena = undefined, .excerpts = &.{source} }, null);
            const refs: []Reference = @constCast(excerpts.items[first].refs);
            for (refs, source.refs) |*ref, original| ref.target = map[original.target];
            for (@constCast(excerpts.items[first].symbolic_refs), source.symbolic_refs) |*ref, original| if (original.binding == .local) {
                ref.binding = .{ .local = map[original.binding.local] };
            };
            if (rename) try nameDataByContent(a, &excerpts.items[first], &names, renamed_graph);
        }
    }
    // Both slices come from the arena before it is copied into the set.
    const owned_excerpts = try excerpts.toOwnedSlice(a);
    const owned_source_files = try a.dupe([32]u8, source_files);
    const retained = try Set.retainOwners(arena.allocator(), owned_excerpts);
    return .{ .arena = arena, .excerpts = owned_excerpts, .source_files = owned_source_files, .owners = retained };
}

/// Replace every program-local constant name `excerpt` carries or refers
/// to with its content name (`ContentNames`), as a pack names it.
fn nameDataByContent(a: Allocator, excerpt: *Excerpt, names: *const ContentNames, renamed_graph: ?*const PreparedData) Allocator.Error!void {
    if (excerpt.data_graph) |view| excerpt.data_graph = try renameGraphView(a, view, names, renamed_graph.?);
    for (@constCast(excerpt.relocations)) |*relocation| {
        if (!names.renames(relocation.name)) continue;
        relocation.name = try a.dupe(u8, names.of(relocation.name));
        relocation.scope = .shared;
    }
    for (@constCast(excerpt.data)) |*item| {
        // Renamed metadata belongs to this set, not to the shared catalog.
        // Sever that ownership before changing either names or relocations.
        if (item.owner != null) item.* = try copyData(a, item.*);
        if (names.renames(item.name)) {
            item.name = try a.dupe(u8, names.of(item.name));
            item.program_local_name = false;
        }
        for (@constCast(item.relocations)) |*relocation| {
            if (relocation.external or !names.renames(relocation.name)) continue;
            relocation.name = try a.dupe(u8, names.of(relocation.name));
        }
    }
}

/// Copy a set whose lines index a source-file table it does not carry
/// (`extractPrepared`), keeping its file indices.
pub fn copySet(allocator: Allocator, set: *const Set) Allocator.Error!Set {
    std.debug.assert(set.source_files.len == 0);
    var arena = collections.SingleThreadArena.init(allocator);
    errdefer arena.deinit();
    const a = arena.allocator();
    var excerpts = std.ArrayList(Excerpt).empty;
    try copyExcerpts(a, &excerpts, set, null);
    const owned = try excerpts.toOwnedSlice(a);
    const retained = try Set.retainOwners(arena.allocator(), owned);
    return .{ .arena = arena, .excerpts = owned, .owners = retained };
}

/// Append independently owned excerpt metadata, rebasing set-local references
/// and, given a `file_map`, carrying line file indices through it. Immutable
/// catalog backing is shared and retained by the completed destination set.
fn copyExcerpts(a: Allocator, excerpts: *std.ArrayList(Excerpt), set: *const Set, file_map: ?[]const u32) Allocator.Error!void {
    const first: u32 = @intCast(excerpts.items.len);
    for (set.excerpts) |source| {
        var excerpt = source;
        excerpt.kind = switch (source.kind) {
            .rc_helper => |name| .{ .rc_helper = try a.dupe(u8, name) },
            .entrypoint => |name| .{ .entrypoint = try a.dupe(u8, name) },
            .proc, .message_pool_run, .branch_island => source.kind,
        };
        excerpt.code = try a.dupe(u8, source.code);
        excerpt.frame = try cloneFrame(a, source.frame);
        const refs = try a.dupe(Reference, source.refs);
        for (refs) |*ref| ref.target += first;
        excerpt.refs = refs;
        const symbolic_refs = try a.dupe(SymbolicReference, source.symbolic_refs);
        for (symbolic_refs) |*ref| if (ref.binding == .local) {
            ref.binding.local += first;
        };
        for (symbolic_refs) |*ref| switch (ref.target) {
            .rc_helper => |name| ref.target = .{ .rc_helper = try a.dupe(u8, name) },
            .proc => {},
        };
        excerpt.symbolic_refs = symbolic_refs;
        const lines = try a.dupe(LineEntry, source.lines);
        if (file_map) |map| for (lines) |*line| {
            line.loc = rebindLoc(line.loc, map);
        };
        excerpt.lines = lines;
        if (file_map) |map| excerpt.loc = rebindLoc(source.loc, map);
        excerpt.name = try a.dupe(u8, source.name);
        excerpt.failure_sites = try a.dupe(FailureSite, source.failure_sites);
        const relocations = try a.dupe(NamedRelocation, source.relocations);
        for (relocations) |*relocation| relocation.name = try a.dupe(u8, relocation.name);
        excerpt.relocations = relocations;
        const data = try a.alloc(DataItem, source.data.len);
        for (source.data, data) |item, *owned| owned.* = try cloneData(a, item);
        excerpt.data = data;
        excerpt.data_graph = if (source.data_graph) |graph| try graph.clone(a) else null;
        try excerpts.append(a, excerpt);
    }
}

/// `frame` with its marks owned by `a`.
fn cloneFrame(a: Allocator, frame: ?Frame) Allocator.Error!?Frame {
    var owned = frame orelse return null;
    owned.marks = try a.dupe(eh_frame.FrameMark, owned.marks);
    return owned;
}

/// `loc` with its file index carried from one source-file domain to another
/// through `file_map`, indexed by the source domain's file index.
pub fn rebindLoc(loc: base.SourceLoc, file_map: []const u32) base.SourceLoc {
    if (!loc.hasLocation()) return loc;
    var rebound = loc;
    rebound.file = .some(file_map[loc.fileIndex()]);
    return rebound;
}

/// Why a code buffer could not be lifted into excerpts.
pub const ExtractError = Allocator.Error || error{
    /// Two producer regions overlap. Embedded branch islands are not
    /// independent producers and are retained with their owning region.
    NestedCodeRegion,
    /// Bytes of the code buffer belong to no logged region.
    UncoveredCode,
    /// A reference resolves to an offset inside no region.
    DanglingReference,
    /// A relocation kind an excerpt cannot carry.
    UnsupportedRelocation,
};

/// Content names for the internal constants an excerpt set carries. A
/// constant is a node in a graph of readonly data: its bytes plus pointer
/// relocations to other constants, literal backings, procedures, or refcount
/// helpers. Two programs that hold the same constant must name it the same
/// way in their packs, and two programs that give one program-local name to
/// different constants must not, so every carried item with a
/// `program_local_name` is named by a digest of its content: bytes,
/// alignment, symbol offset, and relocations, with program-local targets by
/// digest and every other target by its name. A `distinct` constant's
/// content holds that identity as well, so two of them keep two names and
/// two addresses even when their bytes are the same. Constants can point at
/// one another in a cycle, as the descriptors of recursive types do; the
/// shared reduction (`base.recursive_digest`) digests each cycle once,
/// whichever graph a program drew for it.
pub const ContentNames = struct {
    allocator: Allocator,
    arena: collections.SingleThreadArena,
    /// Every carried item, by the name its program gave it.
    items: std.StringHashMapUnmanaged(DataItem) = .empty,
    /// Content name of each program-local item.
    names: std.StringHashMapUnmanaged([]const u8) = .empty,

    const domain = "roc.static.data.v3";

    pub fn init(allocator: Allocator, set: *const Set) Allocator.Error!ContentNames {
        var self = ContentNames{ .allocator = allocator, .arena = collections.SingleThreadArena.init(allocator) };
        errdefer self.deinit();
        var collector = DataCollector{ .allocator = allocator };
        defer collector.deinit();
        for (set.excerpts) |excerpt| try collector.add(excerpt);
        try self.nameItems(collector.items.items);
        return self;
    }

    /// Content names for `items`, every one a carried constant together with
    /// every constant it names.
    pub fn initItems(allocator: Allocator, items: []const DataItem) Allocator.Error!ContentNames {
        var self = ContentNames{ .allocator = allocator, .arena = collections.SingleThreadArena.init(allocator) };
        errdefer self.deinit();
        try self.nameItems(items);
        return self;
    }

    /// Content names for the constants an LLVM object pack's object defines
    /// as weak data (design.md "Object Cache Store"). Not every object format
    /// can place a weak symbol inside a datum, so each constant is the datum
    /// whose symbol marks its first byte: one whose symbol sits
    /// `symbol_offset` bytes in is named with that offset folded into every
    /// reference to it, and its code addresses it the same way. Nothing reads
    /// a pack's constants by address, so a `distinct` one is named by its
    /// content alone.
    pub fn initObjectData(allocator: Allocator, exports: []const lir.Program.StaticDataExport) Allocator.Error!ContentNames {
        var self = ContentNames{ .allocator = allocator, .arena = collections.SingleThreadArena.init(allocator) };
        errdefer self.deinit();
        const a = self.arena.allocator();
        const items = try a.alloc(DataItem, exports.len);
        for (exports, items) |data_export, *item| {
            const relocations = try a.alloc(DataRelocation, data_export.relocations.len);
            for (data_export.relocations, relocations) |relocation, *out| {
                const name, const anchor: i64 = switch (relocation.target) {
                    .data_symbol => |target| .{ exports[@backingInt(target)].symbol_name, exports[@backingInt(target)].symbol_offset },
                    .named => .{ relocation.target_symbol_name, 0 },
                };
                out.* = .{
                    .offset = @intCast(relocation.offset),
                    .name = name,
                    .addend = anchor + relocation.addend,
                    .function = switch (relocation.kind) {
                        .address => false,
                        .function_pointer => true,
                    },
                };
            }
            item.* = .{
                .name = data_export.symbol_name,
                .bytes = data_export.bytes,
                .alignment = data_export.alignment,
                .symbol_offset = 0,
                .relocations = relocations,
                .program_local_name = !data_export.is_exported and !data_export.pool_image,
                .pool_image = data_export.pool_image,
            };
        }
        try self.nameItems(items);
        return self;
    }

    /// Index `items`, and give each one its program named for itself its
    /// content name.
    fn nameItems(self: *ContentNames, items: []const DataItem) Allocator.Error!void {
        const allocator = self.allocator;
        try self.items.ensureTotalCapacity(allocator, @intCast(items.len));
        for (items) |item| self.items.putAssumeCapacity(item.name, item);

        var graph = recursive_digest.Graph.init(allocator);
        defer graph.deinit();
        // The items to name, by graph node, and the node of each by its name.
        var locals = std.ArrayList(DataItem).empty;
        defer locals.deinit(allocator);
        var nodes = std.StringHashMapUnmanaged(u32).empty;
        defer nodes.deinit(allocator);
        for (items) |item| {
            if (!item.program_local_name) continue;
            const entry = try nodes.getOrPut(allocator, item.name);
            if (entry.found_existing) continue;
            entry.value_ptr.* = try graph.addNode();
            try locals.append(allocator, item);
        }
        for (locals.items, 0..) |item, node| try self.describeItem(&graph, &nodes, @intCast(node), item);

        var settled = recursive_digest.Settled.init(allocator, domain);
        defer settled.deinit();
        try graph.resolve(&settled, null);
        try self.names.ensureTotalCapacity(allocator, @intCast(locals.items.len));
        for (locals.items, 0..) |item, node| {
            const digest = graph.digest(@intCast(node));
            const content_name = try std.fmt.allocPrint(self.arena.allocator(), content_data_prefix ++ "{s}", .{&std.fmt.bytesToHex(digest[0..16].*, .lower)});
            self.names.putAssumeCapacityNoClobber(item.name, content_name);
        }
    }

    /// Describe `item` to the reduction: its bytes, placement and relocations
    /// as content, with each program-local target a child.
    fn describeItem(self: *ContentNames, graph: *recursive_digest.Graph, nodes: *const std.StringHashMapUnmanaged(u32), node: u32, item: DataItem) Allocator.Error!void {
        graph.beginNode(node);
        var hasher = Sha256.init(.{});
        writeWord(&hasher, @intCast(item.bytes.len));
        hasher.update(item.bytes);
        writeWord(&hasher, item.alignment);
        writeWord(&hasher, item.symbol_offset);
        if (item.distinct) |id| {
            hasher.update("distinct");
            writeWord(&hasher, @backingInt(id));
        }
        // Relocations are described in offset order; ones already in that
        // order are read in place.
        const in_order = std.sort.isSorted(DataRelocation, item.relocations, {}, relocationOffsetBefore);
        const relocations = if (in_order) item.relocations else blk: {
            const sorted = try self.allocator.dupe(DataRelocation, item.relocations);
            std.mem.sort(DataRelocation, sorted, {}, relocationOffsetBefore);
            break :blk sorted;
        };
        defer if (!in_order) self.allocator.free(relocations);
        writeWord(&hasher, @intCast(relocations.len));
        // A list of copies of one value names it once per item, so a
        // relocation naming the same symbol, the same way, as the one before
        // it takes that one's target.
        var previous: ?struct { name: []const u8, code: bool, target: ?u32 } = null;
        for (relocations) |relocation| {
            writeWord(&hasher, relocation.offset);
            writeWide(&hasher, @bitCast(relocation.addend));
            hasher.update(&.{ @intFromBool(relocation.function), @intFromBool(relocation.external) });
            const code = relocation.function or relocation.external;
            const repeated = if (previous) |last| last.code == code and std.mem.eql(u8, last.name, relocation.name) else false;
            if (!repeated) previous = .{
                .name = relocation.name,
                .code = code,
                .target = if (code) null else nodes.get(relocation.name),
            };
            if (previous.?.target) |target| {
                hasher.update("data");
                try graph.putChild(.{ .node = target });
            } else {
                hasher.update("named");
                writeWord(&hasher, @intCast(relocation.name.len));
                hasher.update(relocation.name);
            }
        }
        graph.endNode(node, hasher.finalResult());
    }

    pub fn deinit(self: *ContentNames) void {
        self.names.deinit(self.allocator);
        self.items.deinit(self.allocator);
        self.arena.deinit();
    }

    /// The name a pack gives the symbol its program called `name`.
    pub fn of(self: *const ContentNames, name: []const u8) []const u8 {
        return self.names.get(name) orelse name;
    }

    /// Whether the pack names `name` by content instead.
    pub fn renames(self: *const ContentNames, name: []const u8) bool {
        return self.names.contains(name);
    }

    fn relocationOffsetBefore(_: void, a: DataRelocation, b: DataRelocation) bool {
        return a.offset < b.offset;
    }

    fn writeWord(hasher: *Sha256, value: u32) void {
        var buffer: [4]u8 = undefined;
        std.mem.writeInt(u32, &buffer, value, .little);
        hasher.update(&buffer);
    }

    fn writeWide(hasher: *Sha256, value: u64) void {
        var buffer: [8]u8 = undefined;
        std.mem.writeInt(u64, &buffer, value, .little);
        hasher.update(&buffer);
    }
};

/// Shared immutable graph; indices belong exclusively to this catalog.
pub const DataGraph = struct {
    owner: *DataOwner,
    items: []const PreparedData.Entry,
    code_reachable: []const bool,
};

/// One excerpt's view of a shared data graph: the graph and the excerpt's
/// root items in it.
pub const DataGraphView = struct {
    graph: *const DataGraph,
    roots: []const u32,

    fn clone(self: DataGraphView, a: Allocator) Allocator.Error!DataGraphView {
        return .{ .graph = self.graph, .roots = try a.dupe(u32, self.roots) };
    }
};

/// Collect a union of excerpts' graphs. Each graph node is visited once over
/// the entire collection, even when thousands of procedures share its roots.
pub const DataCollector = struct {
    allocator: Allocator,
    items: std.ArrayList(DataItem) = .empty,
    /// Per graph, the generation that last visited each node: a node is
    /// visited when its stamp is the current generation, so starting a new
    /// generation forgets every visit at once.
    visited: std.AutoHashMapUnmanaged(*const DataGraph, []u32) = .empty,
    generation: u32 = 1,
    pending: std.ArrayList(u32) = .empty,

    pub fn deinit(self: *DataCollector) void {
        var it = self.visited.valueIterator();
        while (it.next()) |stamps| self.allocator.free(stamps.*);
        self.visited.deinit(self.allocator);
        self.items.deinit(self.allocator);
        self.pending.deinit(self.allocator);
    }

    /// Forget every item and visit, keeping the storage: the next `add`
    /// collects an excerpt's own closure, as a fresh collector would.
    pub fn restart(self: *DataCollector) void {
        self.items.clearRetainingCapacity();
        self.generation += 1;
    }

    pub fn add(self: *DataCollector, excerpt: Excerpt) Allocator.Error!void {
        try self.items.appendSlice(self.allocator, excerpt.data);
        if (excerpt.data_graph) |view| try self.addGraph(view);
    }

    fn addGraph(self: *DataCollector, view: DataGraphView) Allocator.Error!void {
        const entry = try self.visited.getOrPut(self.allocator, view.graph);
        if (!entry.found_existing) {
            errdefer _ = self.visited.remove(view.graph);
            const stamps = try self.allocator.alloc(u32, view.graph.items.len);
            @memset(stamps, 0);
            entry.value_ptr.* = stamps;
        }
        const stamps = entry.value_ptr.*;
        try self.pending.appendSlice(self.allocator, view.roots);
        while (self.pending.pop()) |index| {
            if (stamps[index] == self.generation) continue;
            stamps[index] = self.generation;
            const node = view.graph.items[index];
            try self.items.append(self.allocator, node.item);
            for (node.edges) |edge| try self.pending.append(self.allocator, edge orelse base.invariant("prepared constant graph has a missing data target", .{}));
        }
    }
};

/// Whether this excerpt requires program-local bindings that a portable pack
/// cannot supply. Every carried code relocation is an explicit graph root.
pub fn namesProgramLocalSymbols(excerpt: Excerpt) bool {
    for (excerpt.relocations) |relocation| {
        if (relocation.scope == .program and !carriesCodeData(excerpt, relocation.name)) return true;
    }
    for (excerpt.data) |item| for (item.relocations) |relocation| {
        if (relocation.function) return true;
    };
    if (excerpt.data_graph) |view| for (view.roots) |root| {
        if (view.graph.code_reachable[root]) return true;
    };
    return false;
}

fn carriesCodeData(excerpt: Excerpt, name: []const u8) bool {
    for (excerpt.data) |item| if (std.mem.eql(u8, item.name, name)) return true;
    if (excerpt.data_graph) |view| for (view.roots) |root| {
        if (std.mem.eql(u8, view.graph.items[root].item.name, name)) return true;
    };
    return false;
}

/// Materialize only at formats which require a per-procedure flat data list.
pub fn materializeData(a: Allocator, excerpt: Excerpt) Allocator.Error![]DataItem {
    var collector = DataCollector{ .allocator = a };
    defer collector.deinit();
    try collector.add(excerpt);
    return collector.items.toOwnedSlice(a);
}

fn captureGraph(a: Allocator, relocations: []const NamedRelocation, prepared: *const PreparedData) Allocator.Error!?DataGraphView {
    var roots = std.ArrayList(u32).empty;
    errdefer roots.deinit(a);
    for (relocations) |relocation| {
        if (prepared.items.getIndex(relocation.name)) |index| try roots.append(a, @intCast(index));
    }
    if (roots.items.len == 0) return null;
    return .{ .graph = prepared.graph, .roots = try roots.toOwnedSlice(a) };
}

/// Immutable data catalog prepared once by the coordinator. Worker lookups
/// borrow it read-only; retained excerpts share the backing of their reached data.
pub const PreparedData = struct {
    owner: *DataOwner,
    items: std.StringArrayHashMapUnmanaged(Entry),
    graph: *const DataGraph,
    /// Exact outgoing symbol edges, indexed once rather than rescanning large
    /// relocation arrays for every procedure that refers to the same value.
    const Entry = struct { item: DataItem, targets: Targets = .{ .data = &.{}, .all = &.{} }, edges: []const ?u32 = &.{} };

    const Targets = struct { data: []const []const u8, all: []const []const u8 };

    /// Where a catalog's items built from exports keep their payload bytes.
    pub const ExportPayload = union(enum) {
        /// In the catalog's own storage, so the exports may go away first.
        copy,
        /// In the exports themselves, which this keeper (`DataOwner.initKeeper`)
        /// keeps alive. The catalog retains it.
        borrow: *DataOwner,
    };

    pub fn init(
        allocator: Allocator,
        string_exports: []const lir.Program.StaticDataExport,
        constant_exports: []const lir.Program.StaticDataExport,
        export_payload: ExportPayload,
        spliced_data: []const DataItem,
    ) Allocator.Error!PreparedData {
        const owner = try allocator.create(DataOwner);
        owner.* = .{ .allocator = allocator, .arena = collections.SingleThreadArena.init(allocator) };
        errdefer owner.release();
        const a = owner.arena.allocator();
        var items = std.StringArrayHashMapUnmanaged(Entry){};
        for (string_exports) |string_export| {
            const item = DataItem{
                .name = try a.dupe(u8, string_export.symbol_name),
                .bytes = try exportPayloadBytes(a, export_payload, string_export.bytes),
                .alignment = string_export.alignment,
                .symbol_offset = string_export.symbol_offset,
            };
            try items.put(a, item.name, .{ .item = item });
        }
        for (constant_exports) |constant| {
            const relocations = try a.alloc(DataRelocation, constant.relocations.len);
            var copier = NameCopier{};
            for (constant.relocations, relocations) |relocation, *out| {
                const name = switch (relocation.target) {
                    .data_symbol => |target| constant_exports[@backingInt(target)].symbol_name,
                    .named => relocation.target_symbol_name,
                };
                out.* = .{
                    .offset = @intCast(relocation.offset),
                    .name = try copier.copy(a, name),
                    .addend = relocation.addend,
                    .function = switch (relocation.kind) {
                        .address => false,
                        .function_pointer => true,
                    },
                };
            }
            const item = DataItem{
                .name = try a.dupe(u8, constant.symbol_name),
                .bytes = try exportPayloadBytes(a, export_payload, constant.bytes),
                .alignment = constant.alignment,
                .symbol_offset = constant.symbol_offset,
                .relocations = relocations,
                .program_local_name = !constant.is_exported and !constant.pool_image,
                .pool_image = constant.pool_image,
                .distinct = constant.distinct,
            };
            try items.put(a, item.name, .{ .item = item });
        }
        for (spliced_data) |item| {
            const owned = try copyData(a, item);
            try items.put(a, owned.name, .{ .item = owned });
        }
        if (std.math.cast(u32, items.count()) == null) return error.OutOfMemory;
        // Spliced items keep sharing their payload owners' bytes, and items
        // of borrowed exports share the exports' bytes, so this catalog
        // retains those owners; every other item's bytes are this catalog's.
        owner.payload_owners = try retainPayloadOwners(a, spliced_data, switch (export_payload) {
            .copy => null,
            .borrow => |keeper| keeper,
        });
        for (items.values()) |*entry| {
            if (entry.item.payload_owner == null) entry.item.payload_owner = owner;
        }
        var iterator = items.iterator();
        var data = std.ArrayList([]const u8).empty;
        defer data.deinit(allocator);
        var all = std.ArrayList([]const u8).empty;
        defer all.deinit(allocator);
        var seen_data = std.StringHashMap(void).init(allocator);
        defer seen_data.deinit();
        var seen_all = std.StringHashMap(void).init(allocator);
        defer seen_all.deinit();
        while (iterator.next()) |entry| {
            entry.value_ptr.item.owner = owner;
            data.clearRetainingCapacity();
            all.clearRetainingCapacity();
            seen_data.clearRetainingCapacity();
            seen_all.clearRetainingCapacity();
            // Keep the last occurrence of a repeated edge: traversals pop a
            // LIFO work list, so this preserves their existing visit order.
            var i = entry.value_ptr.item.relocations.len;
            while (i > 0) {
                i -= 1;
                const relocation = entry.value_ptr.item.relocations[i];
                if (!(try seen_all.getOrPut(relocation.name)).found_existing)
                    try all.append(allocator, relocation.name);
                if (!relocation.function and !relocation.external and
                    !(try seen_data.getOrPut(relocation.name)).found_existing)
                    try data.append(allocator, relocation.name);
            }
            std.mem.reverse([]const u8, data.items);
            std.mem.reverse([]const u8, all.items);
            entry.value_ptr.targets = .{
                .data = try a.dupe([]const u8, data.items),
                .all = try a.dupe([]const u8, all.items),
            };
            const edges = try a.alloc(?u32, data.items.len);
            for (data.items, edges) |name, *edge| edge.* = if (items.getIndex(name)) |index| @intCast(index) else null;
            entry.value_ptr.edges = edges;
        }
        // Publish the exact transitive code-pointer property once, including
        // cycles. Pack eligibility consumes it without walking every closure.
        const code_reachable = try a.alloc(bool, items.count());
        @memset(code_reachable, false);
        const incoming = try allocator.alloc(std.ArrayList(u32), items.count());
        defer allocator.free(incoming);
        @memset(incoming, .empty);
        defer for (incoming) |*edges| edges.deinit(allocator);
        var work = std.ArrayList(u32).empty;
        defer work.deinit(allocator);
        for (items.values(), 0..) |entry, index| {
            for (entry.edges) |target| if (target) |child| try incoming[child].append(allocator, @intCast(index));
            for (entry.item.relocations) |relocation| if (relocation.function) {
                code_reachable[index] = true;
                try work.append(allocator, @intCast(index));
                break;
            };
        }
        while (work.pop()) |index| {
            for (incoming[index].items) |parent| {
                if (code_reachable[parent]) continue;
                code_reachable[parent] = true;
                try work.append(allocator, parent);
            }
        }
        const graph = try a.create(DataGraph);
        graph.* = .{ .owner = owner, .items = items.values(), .code_reachable = code_reachable };
        return .{ .owner = owner, .items = items, .graph = graph };
    }

    pub fn deinit(self: *PreparedData) void {
        self.owner.release();
    }
};

/// Lift every region of a finished code generator's buffer into an excerpt set.
pub fn extract(
    comptime CG: type,
    allocator: Allocator,
    codegen: *CG,
    proc_specs: []const lir.LIR.LirProcSpec,
    layout_store: *const layout.Store,
    string_exports: []const lir.Program.StaticDataExport,
    constant_exports: []const lir.Program.StaticDataExport,
    spliced_data: []const DataItem,
) ExtractError!Set {
    var prepared = try PreparedData.init(allocator, string_exports, constant_exports, .copy, spliced_data);
    defer prepared.deinit();
    return try extractCataloged(CG, allocator, codegen, proc_specs, layout_store, &prepared);
}

/// `extract` against a data catalog the caller prepared and keeps.
pub fn extractCataloged(
    comptime CG: type,
    allocator: Allocator,
    codegen: *CG,
    proc_specs: []const lir.LIR.LirProcSpec,
    layout_store: *const layout.Store,
    prepared: *const PreparedData,
) ExtractError!Set {
    var set = try extractPrepared(CG, allocator, codegen, proc_specs, layout_store, prepared);
    errdefer set.deinit();
    const source_files = try set.arena.allocator().alloc([32]u8, codegen.store.sourceFileCount());
    for (source_files, 0..) |*identity, file| identity.* = codegen.store.sourceFileModuleIdentity(@intCast(file));
    set.source_files = source_files;
    return set;
}

/// Capture against a shared immutable catalog without scanning module exports.
/// The set's lines index the code generator's own source-file table, which
/// the set does not copy: a session's fragments all share that table.
pub fn extractPrepared(
    comptime CG: type,
    allocator: Allocator,
    codegen: *CG,
    proc_specs: []const lir.LIR.LirProcSpec,
    layout_store: *const layout.Store,
    prepared: *const PreparedData,
) ExtractError!Set {
    var arena = collections.SingleThreadArena.init(allocator);
    errdefer arena.deinit();
    const arena_allocator = arena.allocator();

    const code = codegen.getGeneratedCode();
    const all_regions = try allocator.dupe(CG.CodeRegion, codegen.codeRegions());
    defer allocator.free(all_regions);
    std.mem.sort(CG.CodeRegion, all_regions, {}, regionStartsBefore(CG.CodeRegion));
    // An island inside a procedure is already carried by that procedure's
    // bytes. Top-level islands remain placement-owned, as before.
    var region_count: usize = 0;
    var containing_end: usize = 0;
    for (all_regions) |region| {
        if (region.kind == .branch_island and region.start < containing_end and region.end <= containing_end) continue;
        all_regions[region_count] = region;
        region_count += 1;
        containing_end = region.end;
    }
    const regions = all_regions[0..region_count];

    var covered: usize = 0;
    for (regions) |region| {
        if (region.start < covered) return error.NestedCodeRegion;
        if (region.start != covered) return error.UncoveredCode;
        covered = region.end;
    }
    if (covered != code.len) return error.UncoveredCode;

    const unwind = codegen.getUnwindFunctions();
    const unwind_marks = codegen.getUnwindMarks();
    const relocations = try codegen.excerptRelocations(allocator);
    defer allocator.free(relocations);
    // Each symbol's name, copied into the set once however many relocations
    // name it, by symbol id.
    const owned_names = try allocator.alloc(?[]const u8, codegen.getSymbolNames().len);
    defer allocator.free(owned_names);
    @memset(owned_names, null);
    const refs = codegen.codeRefs();
    for (relocations) |relocation| switch (relocation) {
        .local_data => return error.UnsupportedRelocation,
        .retired, .linked_function, .linked_data => {},
    };

    // Standalone branch islands belong to this placement, not the excerpt
    // set. Embedded reservations stay inside their owning bytes but every
    // reference still records its logical target for final placement.
    const excerpt_of_region = try allocator.alloc(?u32, regions.len);
    defer allocator.free(excerpt_of_region);
    var excerpt_count: u32 = 0;
    for (regions, 0..) |region, index| {
        excerpt_of_region[index] = if (regionHasExcerpt(region.kind)) excerpt_count else null;
        if (regionHasExcerpt(region.kind)) excerpt_count += 1;
    }

    // Each reference and relocation belongs to the one region its offset
    // falls in. Grouping them once keeps extraction linear in the program's
    // size; within a region they keep their emission order.
    var ref_groups = try RegionGroups.init(CG, allocator, regions, refs.len, refs, refSite);
    defer ref_groups.deinit(allocator);
    var relocation_groups = try RegionGroups.init(CG, allocator, regions, relocations.len, relocations, relocationOffset);
    defer relocation_groups.deinit(allocator);
    var frame_of_entry = std.AutoHashMap(usize, usize).init(allocator);
    defer frame_of_entry.deinit();
    for (unwind, 0..) |function, index| {
        const entry = try frame_of_entry.getOrPut(function.start_offset);
        if (!entry.found_existing) entry.value_ptr.* = index;
    }
    var message_runs = try MessageRuns.init(CG, allocator, regions);
    defer message_runs.deinit(allocator);

    const excerpts = try arena_allocator.alloc(Excerpt, excerpt_count);
    for (regions, 0..) |region, region_index| {
        const index = excerpt_of_region[region_index] orelse continue;
        const kind: Kind = switch (region.kind) {
            .proc => |proc_id| .{ .proc = proc_specs[@backingInt(proc_id)].identity },
            .rc_helper => |key| .{ .rc_helper = try LirCodeGenMod.compiledRcHelperSymbolName(arena_allocator, layout_store, key) },
            .entrypoint => |name| .{ .entrypoint = try arena_allocator.dupe(u8, name) },
            .message_pool_run => .message_pool_run,
            .branch_island, .hosted_stub => unreachable, // regionHasExcerpt is false for these, so excerpt_of_region skipped them above
            .spliced_proc => |identity| .{ .proc = identity },
            .spliced_helper => .{ .rc_helper = try arena_allocator.dupe(u8, codegen.splicedHelperName(region.start + region.entry) orelse return error.DanglingReference) },
        };

        const frame: ?Frame = if (frame_of_entry.get(region.start + region.entry)) |function_index| frame: {
            const function = unwind[function_index];
            break :frame .{
                .prologue_size = function.prologue_size,
                .stack_alloc = function.stack_alloc,
                .frame_size = function.frame_size,
                .callee_saved_mask = function.callee_saved_mask,
                .epilogue_offset = function.epilogue_offset,
                .uses_frame_pointer = function.uses_frame_pointer,
                .marks = try arena_allocator.dupe(eh_frame.FrameMark, unwind_marks[function.marks_start..][0..function.marks_len]),
            };
        } else null;

        // Code whose identity names it reaches a procedure whose identity
        // names its template by site (`LIR.LirProcSpec.code_key`) by that
        // identity, never by a copy of its code: a program the excerpt is
        // spliced into calls its own code of the procedure.
        const region_names_code = switch (region.kind) {
            .proc => |proc_id| proc_specs[@backingInt(proc_id)].code_key == null,
            .rc_helper, .entrypoint, .message_pool_run, .branch_island, .hosted_stub, .spliced_proc, .spliced_helper => true,
        };
        var region_refs = std.ArrayList(Reference).empty;
        var symbolic_refs = std.ArrayList(SymbolicReference).empty;
        for (ref_groups.of(region_index)) |ref_index| {
            const ref = refs[ref_index];
            const symbolic_target: ?@FieldType(SymbolicReference, "target") = switch (ref.target) {
                .proc => |proc_id| if (codegen.compiledProcSymbol(proc_id) == null or
                    (region_names_code and proc_specs[@backingInt(proc_id)].code_key != null))
                    .{ .proc = proc_specs[@backingInt(proc_id)].identity }
                else
                    null,
                .rc_helper => |key| if (codegen.compiledRcHelperOffset(key) == null) .{ .rc_helper = try LirCodeGenMod.compiledRcHelperSymbolName(arena_allocator, layout_store, key) } else null,
                .message, .offset => null,
            };
            if (symbolic_target) |target| {
                try symbolic_refs.append(arena_allocator, .{
                    .site = @intCast(ref.site - region.start),
                    .form = switch (ref.form) {
                        .call => .call,
                        .addr => .addr,
                        .jump => .jump,
                    },
                    .veneer = if (codegen.codeRefVeneer(ref.site)) |offset| if (offset >= region.start and offset < region.end) @intCast(offset - region.start) else null else null,
                    .target = target,
                });
                continue;
            }
            const target_offset: usize = switch (ref.target) {
                .proc => |proc_id| (codegen.compiledProcSymbol(proc_id) orelse return error.DanglingReference).code_start,
                .rc_helper => |key| codegen.compiledRcHelperOffset(key) orelse return error.DanglingReference,
                .message => |message_offset| message_runs.codeOffset(regions, message_offset) orelse return error.DanglingReference,
                .offset => |offset| offset,
            };
            const target_region = regionContaining(CG, regions, target_offset) orelse return error.DanglingReference;
            const target_index = excerpt_of_region[target_region] orelse return error.DanglingReference;
            if (region_names_code) site: {
                const target_proc = switch (regions[target_region].kind) {
                    .proc => |proc_id| proc_id,
                    .rc_helper, .entrypoint, .message_pool_run, .branch_island, .hosted_stub, .spliced_proc, .spliced_helper => break :site,
                };
                if (proc_specs[@backingInt(target_proc)].code_key == null) break :site;
                if (target_offset != regions[target_region].start + regions[target_region].entry) return error.DanglingReference;
                try symbolic_refs.append(arena_allocator, .{
                    .site = @intCast(ref.site - region.start),
                    .form = switch (ref.form) {
                        .call => .call,
                        .addr => .addr,
                        .jump => .jump,
                    },
                    .veneer = if (codegen.codeRefVeneer(ref.site)) |offset| if (offset >= region.start and offset < region.end) @intCast(offset - region.start) else null else null,
                    .target = .{ .proc = proc_specs[@backingInt(target_proc)].identity },
                });
                continue;
            }
            try region_refs.append(arena_allocator, .{
                .site = @intCast(ref.site - region.start),
                .form = switch (ref.form) {
                    .call => .call,
                    .addr => .addr,
                    .jump => .jump,
                },
                .target = target_index,
                .delta = @intCast(target_offset - regions[target_region].start),
                .veneer = .of(if (codegen.codeRefVeneer(ref.site)) |offset| if (offset >= region.start and offset < region.end) @intCast(offset - region.start) else null else null),
            });
        }

        var region_relocations = std.ArrayList(NamedRelocation).empty;
        for (relocation_groups.of(region_index)) |relocation_index| {
            const relocation = relocations[relocation_index];
            const offset = relocation.getOffset();
            try region_relocations.append(arena_allocator, switch (relocation) {
                .linked_function => |function| .{
                    .offset = @intCast(offset - region.start),
                    .name = try ownedSymbolName(CG, arena_allocator, codegen, owned_names, function.symbol),
                    .scope = codegen.symbolScope(function.symbol),
                    .kind = .{ .function = function.kind },
                },
                .linked_data => |data| .{
                    .offset = @intCast(offset - region.start),
                    .name = try ownedSymbolName(CG, arena_allocator, codegen, owned_names, data.symbol),
                    .scope = codegen.symbolScope(data.symbol),
                    .kind = .{ .data = data.kind },
                },
                .retired, .local_data => unreachable, // the switch above skipped or rejected these kinds
            });
        }

        // Every data item the region names, then every item those name, so
        // an excerpt carries the whole constant graph it points into.
        const region_graph = try captureGraph(arena_allocator, region_relocations.items, prepared);

        // Lines and failure sites are in code offset order, so each region's
        // are one contiguous run found by search. A failing call's return
        // address may be the region's end.
        const all_lines = codegen.getLineEntries();
        var lines = std.ArrayList(LineEntry).empty;
        for (all_lines[firstAtOrAfter(LineEntry, all_lines, region.start)..]) |line| {
            if (line.offset >= region.end) break;
            try lines.append(arena_allocator, .{ .offset = @intCast(line.offset - region.start), .loc = line.loc, .region = line.region });
        }
        const all_failure_sites = codegen.getFailureSites();
        var failure_sites = std.ArrayList(FailureSite).empty;
        for (all_failure_sites[firstAtOrAfter(FailureSite, all_failure_sites, region.start + 1)..]) |site| {
            if (site.offset > region.end) break;
            try failure_sites.append(arena_allocator, .{ .offset = @intCast(site.offset - region.start), .meaning = site.meaning });
        }
        const excerpt_code = code_bytes: {
            const bytes = try arena_allocator.dupe(u8, code[region.start..region.end]);
            codegen.normalizeExcerptCode(region.start, bytes);
            for (region_refs.items) |ref| CG.normalizeExcerptRefSite(bytes, ref.site, codeRefForm(ref.form), if (ref.veneer.get()) |offset| offset else null);
            for (symbolic_refs.items) |ref| CG.normalizeExcerptRefSite(bytes, ref.site, codeRefForm(ref.form), if (ref.veneer) |offset| offset else null);
            break :code_bytes bytes;
        };
        // A procedure placed from another set carries the location and name
        // that set recorded; any other has its own.
        const source: struct { loc: base.SourceLoc = .none, name: []const u8 = "" } = switch (region.kind) {
            .proc => |proc_id| if (codegen.assembledProcSource(proc_specs[@backingInt(proc_id)].identity)) |placed|
                .{ .loc = placed.loc, .name = placed.name }
            else
                .{ .loc = codegen.store.procLoc(proc_id), .name = codegen.store.procDebugName(proc_id) orelse "" },
            .spliced_proc => |identity| if (codegen.assembledProcSource(identity)) |placed|
                .{ .loc = placed.loc, .name = placed.name }
            else
                .{},
            .rc_helper, .entrypoint, .message_pool_run, .branch_island, .hosted_stub, .spliced_helper => .{},
        };
        excerpts[index] = .{
            .kind = kind,
            .code = excerpt_code,
            .entry = @intCast(region.entry),
            .frame = frame,
            .refs = try region_refs.toOwnedSlice(arena_allocator),
            .symbolic_refs = try symbolic_refs.toOwnedSlice(arena_allocator),
            .lines = try lines.toOwnedSlice(arena_allocator),
            .failure_sites = try failure_sites.toOwnedSlice(arena_allocator),
            .relocations = try region_relocations.toOwnedSlice(arena_allocator),
            .data = &.{},
            .data_graph = region_graph,
            .loc = source.loc,
            .name = try arena_allocator.dupe(u8, source.name),
        };
    }

    const retained = try Set.retainOwners(arena.allocator(), excerpts);
    return .{ .arena = arena, .excerpts = excerpts, .owners = retained };
}

fn refSite(ref: anytype) ?usize {
    return ref.site;
}

fn relocationOffset(relocation: anytype) ?usize {
    return switch (relocation) {
        .retired => null,
        .linked_function, .linked_data => @intCast(relocation.getOffset()),
        .local_data => unreachable, // extraction rejected these kinds before grouping relocations
    };
}

/// The indices of a list's items grouped by the code region their offsets
/// fall in, each group in list order.
const RegionGroups = struct {
    /// `items[starts[r]..starts[r + 1]]` are region `r`'s item indices.
    starts: []u32,
    items: []u32,

    fn init(
        comptime CG: type,
        allocator: Allocator,
        regions: []const CG.CodeRegion,
        count: usize,
        list: anytype,
        comptime offsetOf: anytype,
    ) Allocator.Error!RegionGroups {
        const region_of = try allocator.alloc(?u32, count);
        defer allocator.free(region_of);
        const starts = try allocator.alloc(u32, regions.len + 1);
        errdefer allocator.free(starts);
        @memset(starts, 0);
        var grouped: usize = 0;
        for (list, region_of) |item, *region| {
            region.* = if (offsetOf(item)) |offset|
                if (regionContaining(CG, regions, offset)) |found| @intCast(found) else null
            else
                null;
            if (region.*) |found| {
                starts[found + 1] += 1;
                grouped += 1;
            }
        }
        for (1..starts.len) |index| starts[index] += starts[index - 1];
        const items = try allocator.alloc(u32, grouped);
        errdefer allocator.free(items);
        const next = try allocator.dupe(u32, starts[0..regions.len]);
        defer allocator.free(next);
        for (region_of, 0..) |maybe_region, item_index| {
            const region = maybe_region orelse continue;
            items[next[region]] = @intCast(item_index);
            next[region] += 1;
        }
        return .{ .starts = starts, .items = items };
    }

    fn of(self: *const RegionGroups, region: usize) []const u32 {
        return self.items[self.starts[region]..self.starts[region + 1]];
    }

    fn deinit(self: *RegionGroups, allocator: Allocator) void {
        allocator.free(self.starts);
        allocator.free(self.items);
    }
};

/// The message pool runs of a placement, for finding the run a message
/// byte was placed in: the last run in placement order that starts at or
/// before the message.
const MessageRuns = struct {
    /// Pool offset each run starts at, ascending.
    pool_from: []u32,
    /// For each entry of `pool_from`, the latest placement position among
    /// the runs starting at or before it.
    latest_region: []u32,

    const Run = struct { pool_from: u32, region: u32 };

    fn init(comptime CG: type, allocator: Allocator, regions: []const CG.CodeRegion) Allocator.Error!MessageRuns {
        var runs = std.ArrayList(Run).empty;
        defer runs.deinit(allocator);
        for (regions, 0..) |region, index| switch (region.kind) {
            .message_pool_run => |pool_from| try runs.append(allocator, .{ .pool_from = pool_from, .region = @intCast(index) }),
            .proc, .rc_helper, .entrypoint, .branch_island, .hosted_stub, .spliced_proc, .spliced_helper => {},
        };
        std.mem.sort(Run, runs.items, {}, struct {
            fn lessThan(_: void, lhs: Run, rhs: Run) bool {
                return lhs.pool_from < rhs.pool_from;
            }
        }.lessThan);
        const pool_from = try allocator.alloc(u32, runs.items.len);
        errdefer allocator.free(pool_from);
        const latest_region = try allocator.alloc(u32, runs.items.len);
        var latest: u32 = 0;
        for (runs.items, pool_from, latest_region) |run, *from, *region| {
            latest = @max(latest, run.region);
            from.* = run.pool_from;
            region.* = latest;
        }
        return .{ .pool_from = pool_from, .latest_region = latest_region };
    }

    fn codeOffset(self: *const MessageRuns, regions: anytype, message_offset: u32) ?usize {
        // The number of runs starting at or before the message.
        var low: usize = 0;
        var high: usize = self.pool_from.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            if (self.pool_from[mid] <= message_offset) low = mid + 1 else high = mid;
        }
        if (low == 0) return null;
        const region = regions[self.latest_region[low - 1]];
        return region.start + (message_offset - region.kind.message_pool_run);
    }

    fn deinit(self: *MessageRuns, allocator: Allocator) void {
        allocator.free(self.pool_from);
        allocator.free(self.latest_region);
    }
};

/// Index of the first entry, in offset order, at or after `offset`.
fn firstAtOrAfter(comptime T: type, items: []const T, offset: usize) usize {
    var low: usize = 0;
    var high: usize = items.len;
    while (low < high) {
        const mid = low + (high - low) / 2;
        if (items[mid].offset < offset) low = mid + 1 else high = mid;
    }
    return low;
}

/// `symbol`'s name, copied into the set's arena the first time it is asked for.
fn ownedSymbolName(comptime CG: type, arena_allocator: Allocator, codegen: *const CG, owned_names: []?[]const u8, symbol: anytype) Allocator.Error![]const u8 {
    const slot = &owned_names[@backingInt(symbol)];
    if (slot.*) |name| return name;
    const name = try arena_allocator.dupe(u8, codegen.symbolName(symbol));
    slot.* = name;
    return name;
}

fn captureData(
    allocator: Allocator,
    arena_allocator: Allocator,
    relocations: []const NamedRelocation,
    prepared: *const PreparedData,
) ExtractError![]const DataItem {
    var data = std.ArrayList(DataItem).empty;
    var pending = std.ArrayList([]const u8).empty;
    defer pending.deinit(allocator);
    var seen = std.StringHashMap(void).init(allocator);
    defer seen.deinit();
    for (relocations) |relocation| {
        const item = prepared.items.get(relocation.name) orelse continue;
        try pending.append(allocator, item.item.name);
    }
    while (pending.pop()) |name| {
        const visited = try seen.getOrPut(name);
        if (visited.found_existing) continue;
        const item = prepared.items.get(name) orelse return error.DanglingReference;
        try data.append(arena_allocator, try cloneData(arena_allocator, item.item));
        try pending.appendSlice(allocator, item.targets.data);
    }
    return try data.toOwnedSlice(arena_allocator);
}

/// Append to `out` the constants of `catalog` named `roots`, and every
/// constant they name, transitively, each once. The items stay borrowed from
/// the catalog.
pub fn dataClosure(
    allocator: Allocator,
    catalog: *const PreparedData,
    roots: []const []const u8,
    out: *std.ArrayList(DataItem),
) (Allocator.Error || error{DanglingReference})!void {
    var pending = std.ArrayList([]const u8).empty;
    defer pending.deinit(allocator);
    var seen = std.StringHashMap(void).init(allocator);
    defer seen.deinit();
    var index = roots.len;
    while (index > 0) {
        index -= 1;
        try pending.append(allocator, roots[index]);
    }
    while (pending.pop()) |name| {
        if ((try seen.getOrPut(name)).found_existing) continue;
        const item = catalog.items.get(name) orelse return error.DanglingReference;
        try out.append(allocator, item.item);
        try pending.appendSlice(allocator, item.targets.data);
    }
}

/// Whether a region lifts into an excerpt. Branch islands belong to one
/// placement of the code, and a hosted stub exists only in the evaluator's
/// image.
fn regionHasExcerpt(kind: anytype) bool {
    return switch (kind) {
        .branch_island, .hosted_stub => false,
        .proc, .rc_helper, .entrypoint, .message_pool_run, .spliced_proc, .spliced_helper => true,
    };
}

fn regionStartsBefore(comptime Region: type) fn (void, Region, Region) bool {
    return struct {
        fn lessThan(_: void, lhs: Region, rhs: Region) bool {
            return lhs.start < rhs.start;
        }
    }.lessThan;
}

fn regionContaining(comptime CG: type, regions: []const CG.CodeRegion, offset: usize) ?usize {
    var low: usize = 0;
    var high: usize = regions.len;
    while (low < high) {
        const mid = low + (high - low) / 2;
        const region = regions[mid];
        if (offset < region.start) {
            high = mid;
        } else if (offset >= region.end) {
            low = mid + 1;
        } else {
            return mid;
        }
    }
    return null;
}

/// What a linked program's code is reached from: the procedures the host
/// calls through entry wrappers, and the constants the host binds by name.
pub const ImageRoots = struct {
    procs: []const lir.ProcIdentity,
    data: []const []const u8,
    /// Keep every entrypoint wrapper of the set: a whole program's roots.
    entrypoints: bool = false,
    /// Further names code and constants relocate to that name a helper
    /// excerpt, by the helper's excerpt name.
    helper_aliases: *const std.StringHashMap([]const u8),
};

/// The excerpts of `set` that the image's roots reach: through
/// references, through relocations to a procedure's or helper's symbol, and
/// through the constants code names, whose relocations reach further code.
/// Code a program declares but nothing reaches (a lambda-set member lowered
/// only so a spliced entry could call it, which the entry never does) is
/// left out, so the image holds the same code however its procedures were
/// provided. The result keeps set order.
pub fn retainReachable(allocator: Allocator, set: *const Set, catalog: *const PreparedData, roots: ImageRoots) Allocator.Error!Set {
    var by_name = std.StringHashMap(u32).init(allocator);
    defer by_name.deinit();
    var names_arena = collections.SingleThreadArena.init(allocator);
    defer names_arena.deinit();
    const names_allocator = names_arena.allocator();
    var by_proc = std.AutoHashMap(lir.ProcIdentity, u32).init(allocator);
    defer by_proc.deinit();
    for (set.excerpts, 0..) |excerpt, index| switch (excerpt.kind) {
        .proc => |identity| {
            try by_proc.put(identity, @intCast(index));
            try by_name.put(try identity.symbolName(names_allocator), @intCast(index));
        },
        .rc_helper => |name| try by_name.put(name, @intCast(index)),
        .entrypoint, .message_pool_run, .branch_island => {},
    };
    var aliases = roots.helper_aliases.iterator();
    while (aliases.next()) |alias| {
        if (by_name.get(alias.value_ptr.*)) |index| try by_name.put(alias.key_ptr.*, index);
    }

    const reached = try allocator.alloc(bool, set.excerpts.len);
    defer allocator.free(reached);
    @memset(reached, false);
    var excerpt_work = std.ArrayList(u32).empty;
    defer excerpt_work.deinit(allocator);
    var data_work = std.ArrayList([]const u8).empty;
    defer data_work.deinit(allocator);
    var data_seen = std.StringHashMap(void).init(allocator);
    defer data_seen.deinit();

    for (roots.procs) |identity| if (by_proc.get(identity)) |index| try excerpt_work.append(allocator, index);
    if (roots.entrypoints) for (set.excerpts, 0..) |excerpt, index| {
        if (excerpt.kind == .entrypoint) try excerpt_work.append(allocator, @intCast(index));
    };
    for (roots.data) |name| try data_work.append(allocator, name);
    while (excerpt_work.items.len != 0 or data_work.items.len != 0) {
        while (excerpt_work.pop()) |index| {
            if (reached[index]) continue;
            reached[index] = true;
            const excerpt = set.excerpts[index];
            for (excerpt.refs) |ref| try excerpt_work.append(allocator, ref.target);
            for (excerpt.symbolic_refs) |ref| {
                const target = switch (ref.binding) {
                    .local => |target_index| @as(?u32, target_index),
                    .absent => null,
                    .unresolved => switch (ref.target) {
                        .proc => |identity| by_proc.get(identity),
                        .rc_helper => |name| by_name.get(name),
                    },
                };
                if (target) |target_index| try excerpt_work.append(allocator, target_index);
            }
            for (excerpt.relocations) |relocation| try data_work.append(allocator, relocation.name);
            for (excerpt.data) |item| try data_work.append(allocator, item.name);
            if (excerpt.data_graph) |view| for (view.roots) |root| try data_work.append(allocator, view.graph.items[root].item.name);
        }
        while (data_work.pop()) |name| {
            if (by_name.get(name)) |index| {
                try excerpt_work.append(allocator, index);
                continue;
            }
            if ((try data_seen.getOrPut(name)).found_existing) continue;
            const item = catalog.items.get(name) orelse continue;
            try data_work.appendSlice(allocator, item.targets.all);
        }
    }

    const new_index = try allocator.alloc(u32, set.excerpts.len);
    defer allocator.free(new_index);
    var kept: u32 = 0;
    for (reached, new_index) |is_reached, *index| {
        index.* = kept;
        if (is_reached) kept += 1;
    }
    var arena = collections.SingleThreadArena.init(allocator);
    errdefer arena.deinit();
    const a = arena.allocator();
    const excerpts = try a.alloc(Excerpt, kept);
    var written: usize = 0;
    for (set.excerpts, reached) |source, is_reached| {
        if (!is_reached) continue;
        var excerpt = source;
        excerpt.kind = switch (source.kind) {
            .rc_helper => |name| .{ .rc_helper = try a.dupe(u8, name) },
            .entrypoint => |name| .{ .entrypoint = try a.dupe(u8, name) },
            .proc, .message_pool_run, .branch_island => source.kind,
        };
        excerpt.code = try a.dupe(u8, source.code);
        excerpt.frame = try cloneFrame(a, source.frame);
        const refs = try a.dupe(Reference, source.refs);
        for (refs) |*ref| ref.target = new_index[ref.target];
        excerpt.refs = refs;
        const symbolic_refs = try a.dupe(SymbolicReference, source.symbolic_refs);
        for (symbolic_refs) |*ref| if (ref.binding == .local) {
            ref.binding.local = new_index[ref.binding.local];
        };
        for (symbolic_refs) |*ref| switch (ref.target) {
            .rc_helper => |name| ref.target = .{ .rc_helper = try a.dupe(u8, name) },
            .proc => {},
        };
        excerpt.symbolic_refs = symbolic_refs;
        excerpt.lines = try a.dupe(LineEntry, source.lines);
        excerpt.failure_sites = try a.dupe(FailureSite, source.failure_sites);
        const relocations = try a.dupe(NamedRelocation, source.relocations);
        for (relocations) |*relocation| relocation.name = try a.dupe(u8, relocation.name);
        excerpt.relocations = relocations;
        const data = try a.alloc(DataItem, source.data.len);
        for (source.data, data) |item, *owned| owned.* = try cloneData(a, item);
        excerpt.data = data;
        excerpt.data_graph = if (source.data_graph) |graph| try graph.clone(a) else null;
        excerpts[written] = excerpt;
        written += 1;
    }
    // Allocated before the arena is copied into the result, which must own
    // every node.
    const source_files = try a.dupe([32]u8, set.source_files);
    const retained = try Set.retainOwners(arena.allocator(), excerpts);
    return .{ .arena = arena, .excerpts = excerpts, .source_files = source_files, .owners = retained };
}

/// A program's machine code in its one layout: every excerpt of the code
/// its procedures and helpers are, compiled for this program or
/// spliced from an object-cache entry, in an order and under names that
/// depend only on what each excerpt is (design.md "Deterministic Dev Images").
/// `data` holds every constant the code names, and every constant a
/// host-visible constant names, under its content name, sorted by name.
pub const ArrangedImage = struct {
    set: Set,
    data: []const ArrangedDatum,

    pub fn deinit(self: *ArrangedImage) void {
        self.set.deinit();
    }
};

fn renameGraphView(a: Allocator, view: DataGraphView, names: *const ContentNames, renamed: *const PreparedData) Allocator.Error!DataGraphView {
    const roots = try a.alloc(u32, view.roots.len);
    for (view.roots, roots) |old_root, *root| root.* = @intCast(renamed.items.getIndex(names.of(view.graph.items[old_root].item.name)).?);
    return .{ .graph = renamed.graph, .roots = roots };
}

/// One constant of a arranged image, and whether the host sees it under its
/// own name.
pub const ArrangedDatum = struct {
    item: DataItem,
    host_visible: bool,
};

/// Lay `set` out canonically (`ArrangedImage`). `host_visible` are the
/// constants the host binds by name, with every constant they name; their
/// names are kept, and every other constant is renamed by content
/// (`ContentNames`), so a constant this program named for itself and the
/// same constant carried by a spliced entry are one symbol.
///
/// Excerpts are ordered by what they are: procedures by identity, then
/// refcount helpers by name. A message pool run
/// belongs to the one excerpt whose code addresses it and follows that
/// excerpt, in the order the excerpt first addresses its runs.
pub fn arrange(allocator: Allocator, set: *const Set, host_visible: []const DataItem) Allocator.Error!ArrangedImage {
    var all_items = std.ArrayList(DataItem).empty;
    defer all_items.deinit(allocator);
    var collected = std.StringHashMap(void).init(allocator);
    defer collected.deinit();
    var visible = std.StringHashMap(void).init(allocator);
    defer visible.deinit();
    for (host_visible) |item| {
        // A constant the program named for itself is named by content, so
        // no host can name it.
        if (!item.program_local_name) try visible.put(item.name, {});
        if ((try collected.getOrPut(item.name)).found_existing) continue;
        try all_items.append(allocator, item);
    }
    var collector = DataCollector{ .allocator = allocator };
    defer collector.deinit();
    for (set.excerpts) |excerpt| try collector.add(excerpt);
    for (collector.items.items) |item| {
        if ((try collected.getOrPut(item.name)).found_existing) continue;
        try all_items.append(allocator, item);
    }
    var names = try ContentNames.initItems(allocator, all_items.items);
    defer names.deinit();

    // The owner of each message pool run: the first excerpt whose code
    // addresses it.
    const owner_of = try allocator.alloc(?u32, set.excerpts.len);
    defer allocator.free(owner_of);
    @memset(owner_of, null);
    for (set.excerpts, 0..) |excerpt, index| for (excerpt.refs) |ref| {
        if (set.excerpts[ref.target].kind != .message_pool_run) continue;
        if (owner_of[ref.target] == null) owner_of[ref.target] = @intCast(index);
    };
    var heads = std.ArrayList(u32).empty;
    defer heads.deinit(allocator);
    var unowned_runs = std.ArrayList(u32).empty;
    defer unowned_runs.deinit(allocator);
    for (set.excerpts, 0..) |excerpt, index| switch (excerpt.kind) {
        .message_pool_run => if (owner_of[index] == null) try unowned_runs.append(allocator, @intCast(index)),
        .proc, .rc_helper, .entrypoint, .branch_island => try heads.append(allocator, @intCast(index)),
    };
    std.mem.sort(u32, heads.items, set, canonicalBefore);
    std.mem.sort(u32, unowned_runs.items, set, struct {
        fn lessThan(owner: *const Set, a: u32, b: u32) bool {
            return std.mem.lessThan(u8, owner.excerpts[a].code, owner.excerpts[b].code);
        }
    }.lessThan);

    // `order[new] = old`.
    var order = std.ArrayList(u32).empty;
    defer order.deinit(allocator);
    const placed = try allocator.alloc(bool, set.excerpts.len);
    defer allocator.free(placed);
    @memset(placed, false);
    for (heads.items) |head| {
        try order.append(allocator, head);
        for (set.excerpts[head].refs) |ref| {
            if (set.excerpts[ref.target].kind != .message_pool_run or owner_of[ref.target] != head) continue;
            if (placed[ref.target]) continue;
            placed[ref.target] = true;
            try order.append(allocator, ref.target);
        }
    }
    try order.appendSlice(allocator, unowned_runs.items);
    std.debug.assert(order.items.len == set.excerpts.len);
    const position = try allocator.alloc(u32, set.excerpts.len);
    defer allocator.free(position);
    for (order.items, 0..) |old, new| position[old] = @intCast(new);

    var arena = collections.SingleThreadArena.init(allocator);
    errdefer arena.deinit();
    const a = arena.allocator();
    // Every constant under its content name, renamed once: a constant one
    // name names is one constant, which each excerpt carrying it and the
    // image's data share.
    var renamed_items = std.StringHashMap(DataItem).init(allocator);
    defer renamed_items.deinit();
    try renamed_items.ensureTotalCapacity(@intCast(all_items.items.len));
    for (all_items.items) |item| renamed_items.putAssumeCapacityNoClobber(item.name, try renamedData(a, item, &names));
    var graph_items = std.ArrayList(DataItem).empty;
    defer graph_items.deinit(allocator);
    for (all_items.items) |item| try graph_items.append(allocator, renamed_items.get(item.name).?);
    var renamed_graph: ?PreparedData = if (collector.visited.count() != 0) try PreparedData.init(allocator, &.{}, &.{}, .copy, graph_items.items) else null;
    defer if (renamed_graph) |*graph| graph.deinit();
    const excerpts = try a.alloc(Excerpt, set.excerpts.len);
    for (order.items, excerpts) |old, *out| {
        const source = set.excerpts[old];
        out.* = source;
        out.kind = switch (source.kind) {
            .rc_helper => |name| .{ .rc_helper = try a.dupe(u8, name) },
            .entrypoint => |name| .{ .entrypoint = try a.dupe(u8, name) },
            .proc, .message_pool_run, .branch_island => source.kind,
        };
        out.code = try a.dupe(u8, source.code);
        out.frame = try cloneFrame(a, source.frame);
        const refs = try a.dupe(Reference, source.refs);
        for (refs) |*ref| ref.target = position[ref.target];
        out.refs = refs;
        const symbolic_refs = try a.dupe(SymbolicReference, source.symbolic_refs);
        for (symbolic_refs) |*ref| if (ref.binding == .local) {
            ref.binding.local = position[ref.binding.local];
        };
        for (symbolic_refs) |*ref| switch (ref.target) {
            .rc_helper => |name| ref.target = .{ .rc_helper = try a.dupe(u8, name) },
            .proc => {},
        };
        out.symbolic_refs = symbolic_refs;
        out.lines = try a.dupe(LineEntry, source.lines);
        out.failure_sites = try a.dupe(FailureSite, source.failure_sites);
        const relocations = try a.dupe(NamedRelocation, source.relocations);
        for (relocations) |*relocation| {
            const renamed = names.renames(relocation.name);
            relocation.name = try a.dupe(u8, names.of(relocation.name));
            if (renamed) relocation.scope = .shared;
        }
        out.relocations = relocations;
        const data = try a.alloc(DataItem, source.data.len);
        for (source.data, data) |item, *owned| owned.* = renamed_items.get(item.name) orelse unreachable; // `all_items` holds every excerpt's data by name
        out.data = data;
        if (source.data_graph) |view| out.data_graph = try renameGraphView(a, view, &names, &renamed_graph.?);
    }

    const data = try a.alloc(ArrangedDatum, all_items.items.len);
    var data_len: usize = 0;
    var seen = std.StringHashMap(void).init(allocator);
    defer seen.deinit();
    for (all_items.items) |item| {
        const renamed = renamed_items.get(item.name) orelse unreachable; // every collected item was renamed above
        // Distinct program constants with the same content are one symbol.
        if ((try seen.getOrPut(renamed.name)).found_existing) continue;
        data[data_len] = .{ .item = renamed, .host_visible = visible.contains(item.name) };
        data_len += 1;
    }
    // The loop above keeps one datum per name, so ordering by name alone is
    // total and an unstable sort orders them exactly as a stable one would.
    std.mem.sortUnstable(ArrangedDatum, data[0..data_len], {}, struct {
        fn lessThan(_: void, lhs: ArrangedDatum, rhs: ArrangedDatum) bool {
            return std.mem.lessThan(u8, lhs.item.name, rhs.item.name);
        }
    }.lessThan);

    const source_files = try a.dupe([32]u8, set.source_files);
    const retained = try Set.retainOwners(arena.allocator(), excerpts);
    return .{ .set = .{ .arena = arena, .excerpts = excerpts, .source_files = source_files, .owners = retained }, .data = data[0..data_len] };
}

/// `item` under its content name, with its relocations renamed the same
/// way, its metadata owned by `a`. Its payload bytes stay shared with the
/// item's `payload_owner`, which the holder of the result retains.
pub fn renamedData(a: Allocator, item: DataItem, names: *const ContentNames) Allocator.Error!DataItem {
    const relocations = try a.dupe(DataRelocation, item.relocations);
    var copier = NameCopier{};
    var previous: ?[]const u8 = null;
    var renamed: []const u8 = &.{};
    for (relocations) |*relocation| {
        const same = if (previous) |name| std.mem.eql(u8, name, relocation.name) else false;
        if (!same) {
            previous = relocation.name;
            renamed = names.of(relocation.name);
        }
        relocation.name = try copier.copy(a, renamed);
    }
    return .{
        .payload_owner = item.payload_owner,
        .name = try a.dupe(u8, names.of(item.name)),
        .bytes = try payloadFor(a, item),
        .alignment = item.alignment,
        .symbol_offset = item.symbol_offset,
        .relocations = relocations,
        .program_local_name = false,
        .pool_image = item.pool_image,
    };
}

/// The canonical order of two head excerpts: by kind, then by what names
/// the excerpt.
fn canonicalBefore(set: *const Set, a: u32, b: u32) bool {
    const lhs = set.excerpts[a].kind;
    const rhs = set.excerpts[b].kind;
    const lhs_rank = canonicalRank(lhs);
    const rhs_rank = canonicalRank(rhs);
    if (lhs_rank != rhs_rank) return lhs_rank < rhs_rank;
    return switch (lhs) {
        .proc => |identity| std.mem.lessThan(u8, &identity.bytes, &rhs.proc.bytes),
        .rc_helper => |name| std.mem.lessThan(u8, name, rhs.rc_helper),
        // Only one placement's own code has these kinds, which name nothing;
        // the code bytes order them.
        .entrypoint => |name| std.mem.lessThan(u8, name, rhs.entrypoint),
        .branch_island, .message_pool_run => std.mem.lessThan(u8, set.excerpts[a].code, set.excerpts[b].code),
    };
}

/// Where a kind of excerpt sorts in canonical order, ahead of any tie-break
/// within the kind.
pub fn canonicalRank(kind: Kind) u8 {
    return switch (kind) {
        .proc => 0,
        .rc_helper => 1,
        .entrypoint => 2,
        .branch_island => 3,
        .message_pool_run => 4,
    };
}

/// Place every excerpt of an arranged image's set into an open code
/// generator, in set order, and resolve every reference. A procedure
/// the program declares lands as that procedure, and a helper whose key the
/// program knows as that helper; any other lands as spliced code, as a
/// splice places it.
///
/// In an image large enough to hold a branch too far from its target for a
/// direct one, on a target where that matters (`LirCodeGen.needsLandingStubs`),
/// an excerpt some branch may be too far from gets a landing stub right
/// before it, and a call by symbol to an excerpt of the image is resolved
/// here like any other reference, so that it too takes a direct branch or
/// lands on the stub (design.md "Branch Target Identification").
pub fn assembleArranged(
    comptime CG: type,
    allocator: Allocator,
    codegen: *CG,
    set: *const Set,
    procs_by_identity: *const std.AutoHashMap(lir.ProcIdentity, lir.LIR.LirProcSpecId),
    helper_keys: *const HelperKeys,
) Allocator.Error!Assembled {
    const starts = try allocator.alloc(usize, set.excerpts.len);
    errdefer allocator.free(starts);
    var plan = try FarPlan.init(CG, allocator, codegen, set);
    defer plan.deinit(allocator);
    var bound_calls: std.ArrayList(BoundCall) = .empty;
    errdefer bound_calls.deinit(allocator);
    for (set.excerpts, starts, 0..) |excerpt, *start, index| {
        const kind: CG.CodeRegionKind = switch (excerpt.kind) {
            .proc => |identity| if (procs_by_identity.get(identity)) |proc_id| .{ .proc = proc_id } else .{ .spliced_proc = identity },
            .rc_helper => |name| if (helper_keys.get(name)) |key| .{ .rc_helper = key } else .spliced_helper,
            .entrypoint => |name| .{ .entrypoint = name },
            .message_pool_run => .{ .message_pool_run = 0 },
            .branch_island => .branch_island,
        };
        const stub: ?usize = if (plan.needsStub(index)) try codegen.appendLandingStub() else null;
        start.* = try codegen.appendAssembledRegion(excerpt.code, kind, excerpt.entry, excerpt.frame);
        if (stub) |offset| {
            try codegen.bindLandingStub(offset, start.* + excerpt.entry);
            plan.stubs[index] = offset;
        }
        try appendMetadata(CG, codegen, excerpt, start.*, .same_domain, .{
            .plan = &plan,
            .source = @intCast(index),
            .allocator = allocator,
            .calls = &bound_calls,
        });
    }
    for (set.excerpts, starts) |excerpt, start| {
        for (excerpt.refs) |ref| {
            const target_start = starts[ref.target];
            switch (ref.form) {
                .call, .jump => if (ref.delta == set.excerpts[ref.target].entry) {
                    if (plan.stubOf(ref.target)) |stub| codegen.setAssembledRefLanding(start + ref.site, stub);
                },
                .addr => {},
            }
            const target: CG.CodeRefTarget = switch (set.excerpts[ref.target].kind) {
                .proc => |identity| if (procs_by_identity.get(identity)) |proc_id| .{ .proc = proc_id } else .{ .offset = target_start + ref.delta },
                .rc_helper => |name| if (helper_keys.get(name)) |key| .{ .rc_helper = key } else .{ .offset = target_start + ref.delta },
                .entrypoint, .message_pool_run, .branch_island => .{ .offset = target_start + ref.delta },
            };
            try codegen.patchAssembledRef(
                start + ref.site,
                switch (ref.form) {
                    .call => .call,
                    .addr => .addr,
                    .jump => .jump,
                },
                target,
                target_start + ref.delta,
            );
        }
    }
    for (bound_calls.items) |call| {
        if (plan.stubOf(call.target)) |stub| codegen.setAssembledRefLanding(call.site, stub);
        const offset = starts[call.target] + set.excerpts[call.target].entry;
        try codegen.patchAssembledRef(call.site, .call, .{ .offset = offset }, offset);
    }
    try codegen.resolveAssembledSymbolicRefs();
    return .{ .starts = starts, .bound_calls = try bound_calls.toOwnedSlice(allocator) };
}

/// A call by symbol that `assembleArranged` resolved to the entry of an
/// excerpt of the image: the call's offset in the code buffer, and the
/// excerpts holding it and named by it.
pub const BoundCall = struct { site: usize, source: u32, target: u32 };

/// Where `assembleArranged` placed an image.
pub const Assembled = struct {
    /// Each excerpt's start.
    starts: []const usize,
    bound_calls: []const BoundCall,

    pub fn deinit(self: *Assembled, allocator: Allocator) void {
        allocator.free(self.starts);
        allocator.free(self.bound_calls);
    }
};

/// What an image too large for every branch in it to be direct needs before
/// its first excerpt is placed. Empty, after one sum over the excerpts, for
/// any other image.
const FarPlan = struct {
    /// Whether some branch to the excerpt may need a veneer.
    far: []bool = &.{},
    /// Each excerpt's landing stub, once placed.
    stubs: []?usize = &.{},
    /// The excerpts a call by symbol may name.
    by_name: std.StringHashMapUnmanaged(u32) = .empty,
    /// The names of `by_name`'s procedures.
    names: []u8 = &.{},

    fn init(comptime CG: type, allocator: Allocator, codegen: *const CG, set: *const Set) Allocator.Error!FarPlan {
        // Each reference and each relocation can add one veneer or stub,
        // behind its own branch over it, and each excerpt a landing stub.
        var code_bytes: usize = 0;
        var added_bytes: usize = 0;
        for (set.excerpts) |excerpt| {
            code_bytes += excerpt.code.len;
            added_bytes += (excerpt.refs.len + excerpt.symbolic_refs.len + excerpt.relocations.len) * max_far_branch_bytes + landing_stub_bytes;
        }
        if (!codegen.needsLandingStubs(code_bytes + added_bytes)) return .{};

        var plan: FarPlan = .{};
        errdefer plan.deinit(allocator);
        plan.far = try allocator.alloc(bool, set.excerpts.len);
        @memset(plan.far, false);
        plan.stubs = try allocator.alloc(?usize, set.excerpts.len);
        @memset(plan.stubs, null);
        const name_len = lir.ProcIdentity.symbol_name_len;
        plan.names = try allocator.alloc(u8, set.excerpts.len * name_len);
        for (set.excerpts, 0..) |excerpt, index| switch (excerpt.kind) {
            .proc => |identity| {
                const name = identity.writeSymbolName(plan.names[index * name_len ..][0..name_len]);
                try plan.by_name.put(allocator, name, @intCast(index));
            },
            .rc_helper => |name| try plan.by_name.put(allocator, name, @intCast(index)),
            .entrypoint, .message_pool_run, .branch_island => {},
        };

        // `ends[i]` is where excerpt `i` ends counting code alone. Every
        // added byte may land between a branch and its target, so the
        // distance between the two is at most the code from the first
        // excerpt's start to the last one's end plus all of them.
        const ends = try allocator.alloc(usize, set.excerpts.len);
        defer allocator.free(ends);
        var end: usize = 0;
        for (set.excerpts, ends) |excerpt, *out| {
            end += excerpt.code.len;
            out.* = end;
        }
        for (set.excerpts, 0..) |excerpt, index| {
            for (excerpt.refs) |ref| switch (ref.form) {
                .call, .jump => plan.noteBranch(CG, codegen, set, ends, added_bytes, index, ref.target),
                .addr => {},
            };
            for (excerpt.relocations) |relocation| {
                if (plan.boundTarget(relocation)) |target| plan.noteBranch(CG, codegen, set, ends, added_bytes, index, target);
            }
        }
        return plan;
    }

    fn noteBranch(self: *FarPlan, comptime CG: type, codegen: *const CG, set: *const Set, ends: []const usize, added_bytes: usize, from: usize, target: u32) void {
        const first = @min(from, target);
        const last = @max(from, target);
        const span = ends[last] - (ends[first] - set.excerpts[first].code.len);
        if (codegen.mayNeedVeneer(span + added_bytes)) self.far[target] = true;
    }

    fn deinit(self: *FarPlan, allocator: Allocator) void {
        allocator.free(self.far);
        allocator.free(self.stubs);
        self.by_name.deinit(allocator);
        allocator.free(self.names);
    }

    fn needsStub(self: *const FarPlan, index: usize) bool {
        return self.far.len != 0 and self.far[index];
    }

    fn stubOf(self: *const FarPlan, index: u32) ?usize {
        return if (self.stubs.len != 0) self.stubs[index] else null;
    }

    /// The excerpt of the image a call by symbol names.
    fn boundTarget(self: *const FarPlan, relocation: NamedRelocation) ?u32 {
        if (self.by_name.count() == 0 or relocation.kind != .function) return null;
        return self.by_name.get(relocation.name);
    }

    const max_far_branch_bytes = LirCodeGenMod.max_far_branch_bytes;
    const landing_stub_bytes = LirCodeGenMod.landing_stub_bytes;
};

/// Why an excerpt set could not be placed into a program.
pub const AssembleError = Allocator.Error || error{
    /// A procedure excerpt names an identity the program has no proc for.
    UnknownProcIdentity,
    /// A helper excerpt names a helper the program has no key for.
    UnknownRcHelper,
};

/// Keys of the refcount helpers a program can name, by symbol name. A program
/// assembling excerpts from its own compilation fills this from the original
/// code generator's helpers.
pub const HelperKeys = std.StringHashMap(u64);

/// Append every excerpt of `set` to an open code generator in set order and
/// re-resolve every reference to where its target landed.
pub fn assemble(
    comptime CG: type,
    allocator: Allocator,
    codegen: *CG,
    set: *const Set,
    proc_specs: []const lir.LIR.LirProcSpec,
    helper_keys: *const HelperKeys,
) AssembleError!void {
    try append(CG, allocator, codegen, set, proc_specs, helper_keys);
    try codegen.resolveAssembledSymbolicRefs();
}

/// Append a set without requiring externally referenced code to exist yet.
/// Resolve queued references only after all module fragments and helpers land.
pub fn append(
    comptime CG: type,
    allocator: Allocator,
    codegen: *CG,
    set: *const Set,
    proc_specs: []const lir.LIR.LirProcSpec,
    helper_keys: *const HelperKeys,
) AssembleError!void {
    var procs_by_identity = std.AutoHashMap(lir.ProcIdentity, lir.LIR.LirProcSpecId).init(allocator);
    defer procs_by_identity.deinit();
    for (proc_specs, 0..) |proc, index| {
        if (proc.is_static_initializer) continue;
        try procs_by_identity.put(proc.identity, @fromBackingInt(@intCast(@as(u32, @intCast(index)))));
    }

    try appendPrepared(CG, allocator, codegen, set, &procs_by_identity, helper_keys);
}

/// Append using the coordinator's shared identity index. Reusing this index
/// avoids rescanning the module's procedures for every independent fragment.
pub fn appendPrepared(
    comptime CG: type,
    allocator: Allocator,
    codegen: *CG,
    set: *const Set,
    procs_by_identity: *const std.AutoHashMap(lir.ProcIdentity, lir.LIR.LirProcSpecId),
    helper_keys: *const HelperKeys,
) AssembleError!void {
    const starts = try allocator.alloc(usize, set.excerpts.len);
    defer allocator.free(starts);

    for (set.excerpts, 0..) |excerpt, index| {
        const kind: CG.CodeRegionKind = switch (excerpt.kind) {
            .proc => |identity| .{ .proc = procs_by_identity.get(identity) orelse return error.UnknownProcIdentity },
            .rc_helper => |name| .{ .rc_helper = helper_keys.get(name) orelse return error.UnknownRcHelper },
            .entrypoint => |name| .{ .entrypoint = name },
            .message_pool_run => .{ .message_pool_run = 0 },
            .branch_island => .branch_island,
        };
        starts[index] = try codegen.appendAssembledRegion(excerpt.code, kind, excerpt.entry, excerpt.frame);
        try appendMetadata(CG, codegen, excerpt, starts[index], .same_domain, null);
    }

    for (set.excerpts, 0..) |excerpt, index| {
        for (excerpt.refs) |ref| {
            const target_excerpt = set.excerpts[ref.target];
            const target: CG.CodeRefTarget = switch (target_excerpt.kind) {
                .proc => |identity| .{ .proc = procs_by_identity.get(identity) orelse return error.UnknownProcIdentity },
                .rc_helper => |name| .{ .rc_helper = helper_keys.get(name) orelse return error.UnknownRcHelper },
                // Imported pools do not share the destination's message-ID
                // domain. Preserve this exact placed target for later extraction.
                .message_pool_run, .entrypoint, .branch_island => .{ .offset = starts[ref.target] + ref.delta },
            };
            try codegen.patchAssembledRef(
                starts[index] + ref.site,
                switch (ref.form) {
                    .call => .call,
                    .addr => .addr,
                    .jump => .jump,
                },
                target,
                starts[ref.target] + ref.delta,
            );
        }
    }
}

/// How an appended excerpt's lines reach the receiving program: in the same
/// source-file domain, or carried through a file map, which omits the lines
/// of files the receiving program does not have.
const LineBinding = union(enum) {
    same_domain,
    file_map: []const ?u32,
};

/// Where `appendMetadata` records an excerpt's calls by symbol to excerpts of
/// the same image, for `assembleArranged` to resolve.
const CallBinding = struct {
    plan: *const FarPlan,
    /// The excerpt's index in the image.
    source: u32,
    allocator: Allocator,
    calls: *std.ArrayList(BoundCall),
};

/// Register everything an excerpt placed at `start` carries besides its code.
/// Without `binding`, every call by symbol stays a relocation.
fn appendMetadata(comptime CG: type, codegen: *CG, excerpt: Excerpt, start: usize, lines: LineBinding, binding: ?CallBinding) Allocator.Error!void {
    const first_site = codegen.branchSiteCount();
    switch (excerpt.kind) {
        .proc => |identity| {
            try codegen.registerAssembledProc(identity, start + excerpt.entry);
            try codegen.registerAssembledProcSource(identity, switch (lines) {
                .same_domain => excerpt.loc,
                .file_map => |file_map| loc: {
                    if (!excerpt.loc.hasLocation()) break :loc excerpt.loc;
                    var bound = excerpt.loc;
                    bound.file = .some(file_map[excerpt.loc.fileIndex()] orelse
                        base.invariant("a spliced procedure's location names a module the program lacks", .{}));
                    break :loc bound;
                },
            }, excerpt.name);
        },
        .rc_helper => |name| try codegen.registerSplicedHelper(name, start + excerpt.entry),
        .entrypoint, .message_pool_run, .branch_island => {},
    }
    for (excerpt.symbolic_refs) |ref| {
        var rebased = ref;
        rebased.site = @intCast(start + ref.site);
        rebased.veneer = if (ref.veneer) |offset| @intCast(start + offset) else null;
        try codegen.queueAssembledSymbolicRef(rebased);
    }
    for (excerpt.refs) |ref| {
        switch (ref.form) {
            .call => try codegen.registerAssembledRefVeneer(start + ref.site, .call, if (ref.veneer.get()) |veneer| start + veneer else null),
            .jump => try codegen.registerAssembledRefVeneer(start + ref.site, .jump, if (ref.veneer.get()) |veneer| start + veneer else null),
            .addr => {},
        }
    }
    for (excerpt.lines) |line| {
        const loc = switch (lines) {
            .same_domain => line.loc,
            .file_map => |file_map| loc: {
                if (!line.loc.hasLocation()) break :loc line.loc;
                var bound = line.loc;
                // An entry whose lines name a module version the program
                // lacks is never served (`LoadedPacks`), so its lines would
                // differ from the procedure's own.
                bound.file = .some(file_map[line.loc.fileIndex()] orelse
                    base.invariant("a spliced line names a module the program lacks", .{}));
                break :loc bound;
            },
        };
        try codegen.appendAssembledLineEntry(.{ .offset = @intCast(start + line.offset), .loc = loc, .region = line.region });
    }
    for (excerpt.failure_sites) |site| {
        try codegen.appendAssembledFailureSite(.{ .offset = @intCast(start + site.offset), .meaning = site.meaning });
    }
    for (excerpt.relocations) |relocation| {
        if (binding) |bound| if (bound.plan.boundTarget(relocation)) |target| {
            const site = start + relocation.offset;
            try codegen.registerAssembledRefVeneer(site, .call, null);
            try bound.calls.append(bound.allocator, .{ .site = site, .source = bound.source, .target = target });
            continue;
        };
        const symbol = try codegen.internSymbolName(relocation.name, relocation.scope);
        const offset: u64 = start + relocation.offset;
        try codegen.appendAssembledRelocation(switch (relocation.kind) {
            .function => |function_kind| .{ .linked_function = .{ .offset = offset, .symbol = symbol, .kind = function_kind } },
            .data => |data_kind| .{ .linked_data = .{ .offset = offset, .symbol = symbol, .kind = data_kind } },
        });
    }
    codegen.orderBranchSitesFrom(first_site);
}

/// Why a program and its reassembled excerpts disagree.
pub const RoundTripError = ExtractError || AssembleError || error{
    /// The assembled program differs from the compiled one.
    RoundTripMismatch,
};

/// Assemble `original`'s excerpts into `fresh` (an open code generator built
/// with the same inputs) and check that the two agree on code bytes,
/// relocations, unwind records, and region layout. Each placement lays out
/// branch islands for itself, so an image with any is compared by the
/// excerpts the two hold instead.
pub fn verifyRoundTrip(
    comptime CG: type,
    allocator: Allocator,
    original: *CG,
    fresh: *CG,
    proc_specs: []const lir.LIR.LirProcSpec,
    layout_store: *const layout.Store,
    string_exports: []const lir.Program.StaticDataExport,
) RoundTripError!void {
    var set = try extract(CG, allocator, original, proc_specs, layout_store, string_exports, &.{}, &.{});
    defer set.deinit();

    var helper_keys = HelperKeys.init(allocator);
    defer {
        var names = helper_keys.keyIterator();
        while (names.next()) |name| allocator.free(name.*);
        helper_keys.deinit();
    }
    const helpers = try original.compiledRcHelpers(allocator);
    defer allocator.free(helpers);
    for (helpers) |helper| {
        const name = try LirCodeGenMod.compiledRcHelperSymbolName(allocator, layout_store, helper.key);
        errdefer allocator.free(name);
        try helper_keys.putNoClobber(name, helper.key);
    }

    try assemble(CG, allocator, fresh, &set, proc_specs, &helper_keys);
    try fresh.finishImage();

    if (hasBranchIsland(CG, original.codeRegions()) or hasBranchIsland(CG, fresh.codeRegions())) {
        var fresh_set = try extract(CG, allocator, fresh, proc_specs, layout_store, string_exports, &.{}, &.{});
        defer fresh_set.deinit();
        if (set.excerpts.len != fresh_set.excerpts.len) {
            std.debug.print("ROUNDTRIP excerpt count mismatch: original {d}, fresh {d}\n", .{ set.excerpts.len, fresh_set.excerpts.len });
            return error.RoundTripMismatch;
        }
        for (set.excerpts, fresh_set.excerpts, 0..) |lhs, rhs, index| {
            if (sameCode(lhs, rhs)) continue;
            std.debug.print("ROUNDTRIP excerpt mismatch: {s} excerpt {d} of {d}\n", .{ @tagName(lhs.kind), index, set.excerpts.len });
            return error.RoundTripMismatch;
        }
        return;
    }

    const original_code = original.getGeneratedCode();
    const fresh_code = fresh.getGeneratedCode();
    if (!std.mem.eql(u8, original_code, fresh_code)) {
        const common = @min(original_code.len, fresh_code.len);
        var first_diff: usize = common;
        for (0..common) |i| {
            if (original_code[i] != fresh_code[i]) {
                first_diff = i;
                break;
            }
        }
        std.debug.print("ROUNDTRIP code mismatch: original len {d}, fresh len {d}, first difference at {d}\n", .{ original_code.len, fresh_code.len, first_diff });
        for (original.codeRegions()) |region| {
            if (first_diff >= region.start and first_diff < region.end) std.debug.print("  original region {s} [{d}, {d}) entry {d}\n", .{ @tagName(region.kind), region.start, region.end, region.entry });
        }
        for (fresh.codeRegions()) |region| {
            if (first_diff >= region.start and first_diff < region.end) std.debug.print("  fresh region {s} [{d}, {d}) entry {d}\n", .{ @tagName(region.kind), region.start, region.end, region.entry });
        }
        if (first_diff < common) {
            const lo = if (first_diff >= 8) first_diff - 8 else 0;
            const hi = @min(common, first_diff + 8);
            std.debug.print("  original bytes {x}\n  fresh bytes    {x}\n", .{ original_code[lo..hi], fresh_code[lo..hi] });
        }
        return error.RoundTripMismatch;
    }
    if (!relocationsMatch(CG, original, fresh)) {
        std.debug.print("ROUNDTRIP relocation mismatch: original {d}, fresh {d}\n", .{ original.getRelocations().len, fresh.getRelocations().len });
        return error.RoundTripMismatch;
    }
    if (!unwindFunctionsMatch(original, fresh)) {
        std.debug.print("ROUNDTRIP unwind mismatch: original {d}, fresh {d}\n", .{ original.getUnwindFunctions().len, fresh.getUnwindFunctions().len });
        return error.RoundTripMismatch;
    }
    if (!recordsMatch(original.getLineEntries(), fresh.getLineEntries())) {
        std.debug.print("ROUNDTRIP source line mismatch\n", .{});
        return error.RoundTripMismatch;
    }
    if (excerptRegionCount(CG, original.codeRegions()) != excerptRegionCount(CG, fresh.codeRegions())) {
        std.debug.print("ROUNDTRIP region count mismatch: original {d}, fresh {d}\n", .{ original.codeRegions().len, fresh.codeRegions().len });
        return error.RoundTripMismatch;
    }
}

fn hasBranchIsland(comptime CG: type, regions: []const CG.CodeRegion) bool {
    for (regions) |region| if (region.kind == .branch_island) return true;
    return false;
}

/// Whether two excerpts of images with the same excerpts in the same order
/// hold the same code, references, relocations and metadata.
fn sameCode(lhs: Excerpt, rhs: Excerpt) bool {
    if (std.meta.activeTag(lhs.kind) != std.meta.activeTag(rhs.kind)) return false;
    const same_kind = switch (lhs.kind) {
        .proc => |identity| std.meta.eql(identity, rhs.kind.proc),
        .rc_helper => |name| std.mem.eql(u8, name, rhs.kind.rc_helper),
        .entrypoint => |name| std.mem.eql(u8, name, rhs.kind.entrypoint),
        .message_pool_run, .branch_island => true,
    };
    if (!same_kind or lhs.entry != rhs.entry or !std.mem.eql(u8, lhs.code, rhs.code)) return false;
    if ((lhs.frame == null) != (rhs.frame == null)) return false;
    if (lhs.frame) |frame| if (!frame.eql(rhs.frame.?)) return false;
    if (!recordsMatch(lhs.refs, rhs.refs) or !recordsMatch(lhs.lines, rhs.lines) or !recordsMatch(lhs.failure_sites, rhs.failure_sites)) return false;
    if (lhs.symbolic_refs.len != rhs.symbolic_refs.len or lhs.relocations.len != rhs.relocations.len) return false;
    for (lhs.symbolic_refs, rhs.symbolic_refs) |a, b| {
        if (a.site != b.site or a.form != b.form or a.veneer != b.veneer) return false;
        if (std.meta.activeTag(a.target) != std.meta.activeTag(b.target)) return false;
        if (!switch (a.target) {
            .proc => |identity| std.meta.eql(identity, b.target.proc),
            .rc_helper => |name| std.mem.eql(u8, name, b.target.rc_helper),
        }) return false;
    }
    for (lhs.relocations, rhs.relocations) |a, b| {
        if (a.offset != b.offset or a.scope != b.scope or !std.meta.eql(a.kind, b.kind) or !std.mem.eql(u8, a.name, b.name)) return false;
    }
    return true;
}

/// Regions that become excerpts: everything but branch islands, which each
/// placement lays out for itself.
fn excerptRegionCount(comptime CG: type, regions: []const CG.CodeRegion) usize {
    var count: usize = 0;
    for (regions) |region| count += @intFromBool(regionHasExcerpt(region.kind));
    return count;
}

fn relocationsMatch(comptime CG: type, original: *CG, fresh: *CG) bool {
    var original_index: usize = 0;
    var fresh_index: usize = 0;
    const original_relocations = original.getRelocations();
    const fresh_relocations = fresh.getRelocations();
    while (true) {
        while (original_index < original_relocations.len and original_relocations[original_index] == .retired) original_index += 1;
        while (fresh_index < fresh_relocations.len and fresh_relocations[fresh_index] == .retired) fresh_index += 1;
        const original_done = original_index == original_relocations.len;
        const fresh_done = fresh_index == fresh_relocations.len;
        if (original_done or fresh_done) return original_done and fresh_done;
        const lhs = original_relocations[original_index];
        const rhs = fresh_relocations[fresh_index];
        if (!relocationEql(CG, original, fresh, lhs, rhs)) return false;
        original_index += 1;
        fresh_index += 1;
    }
}

fn relocationEql(comptime CG: type, original: *CG, fresh: *CG, lhs: IndexedRelocation, rhs: IndexedRelocation) bool {
    if (std.meta.activeTag(lhs) != std.meta.activeTag(rhs)) return false;
    return switch (lhs) {
        .linked_function => |function| function.offset == rhs.linked_function.offset and function.kind == rhs.linked_function.kind and
            std.mem.eql(u8, original.symbolName(function.symbol), fresh.symbolName(rhs.linked_function.symbol)),
        .linked_data => |data| data.offset == rhs.linked_data.offset and data.kind == rhs.linked_data.kind and
            std.mem.eql(u8, original.symbolName(data.symbol), fresh.symbolName(rhs.linked_data.symbol)),
        .local_data, .retired => false,
    };
}

/// Whether two programs recorded the same functions with the same frame
/// marks, wherever in their mark lists the marks sit.
fn unwindFunctionsMatch(original: anytype, fresh: @TypeOf(original)) bool {
    const original_functions = original.getUnwindFunctions();
    const fresh_functions = fresh.getUnwindFunctions();
    if (original_functions.len != fresh_functions.len) return false;
    for (original_functions, fresh_functions) |lhs, rhs| {
        var lhs_shape = lhs;
        var rhs_shape = rhs;
        lhs_shape.marks_start = 0;
        rhs_shape.marks_start = 0;
        if (!std.meta.eql(lhs_shape, rhs_shape)) return false;
        const lhs_marks = original.getUnwindMarks()[lhs.marks_start..][0..lhs.marks_len];
        const rhs_marks = fresh.getUnwindMarks()[rhs.marks_start..][0..rhs.marks_len];
        if (!recordsMatch(lhs_marks, rhs_marks)) return false;
    }
    return true;
}

fn recordsMatch(original: anytype, fresh: @TypeOf(original)) bool {
    if (original.len != fresh.len) return false;
    for (original, fresh) |lhs, rhs| {
        if (!std.meta.eql(lhs, rhs)) return false;
    }
    return true;
}

/// Where an excerpt from another program's pack lands in this program: on
/// a procedure this program declares (external or its own), or as code that
/// only other spliced excerpts reach.
pub const SpliceError = Allocator.Error;

/// Which stable references to procedures `markReferrers` follows.
pub const ProcSymbols = enum {
    /// Every one: a stable reference to a procedure the receiving program
    /// lowers itself is not followed by a splice, but whether a program
    /// lowers it is not known before lowering, so it counts.
    follow,
    /// None: the marked excerpts are procedures named by site, which every
    /// program that takes an entry referring to one lowers itself.
    skip,
};

/// Mark every excerpt of `set` whose splice would place a marked one:
/// every excerpt that reaches a marked excerpt through references, or
/// through a stable reference to an excerpt of the set (to a procedure
/// only as `proc_symbols` says), transitively.
pub fn markReferrers(allocator: Allocator, set: *const Set, marked: []bool, proc_symbols: ProcSymbols) Allocator.Error!void {
    return markNewReferrers(allocator, set, marked, 0, proc_symbols);
}

/// Extend facts over an append-only graph. Old nodes have no edges into the
/// appended suffix; their already settled facts and bindings remain immutable.
/// Loaded components carry explicit bindings, avoiding a scan of older nodes.
pub fn markNewReferrers(allocator: Allocator, set: *const Set, marked: []bool, first: usize, proc_symbols: ProcSymbols) Allocator.Error!void {
    std.debug.assert(marked.len == set.excerpts.len and first <= marked.len);
    if (first == marked.len) return;
    // With no seed anywhere in the graph, no dependency can propagate one.
    if (std.mem.findScalar(bool, marked, true) == null) return;
    var by_proc = std.AutoHashMap(lir.ProcIdentity, u32).init(allocator);
    defer by_proc.deinit();
    var by_helper = std.StringHashMap(u32).init(allocator);
    defer by_helper.deinit();
    const unresolved = blk: {
        for (set.excerpts[first..]) |excerpt| for (excerpt.symbolic_refs) |ref| {
            if (ref.binding == .unresolved) break :blk true;
        };
        break :blk false;
    };
    if (unresolved) {
        std.debug.assert(first == 0);
        for (set.excerpts, 0..) |excerpt, index| switch (excerpt.kind) {
            .proc => |identity| _ = try by_proc.getOrPutValue(identity, @intCast(index)),
            .rc_helper => |name| _ = try by_helper.getOrPutValue(name, @intCast(index)),
            .entrypoint, .message_pool_run, .branch_island => {},
        };
    }
    var referrers = try allocator.alloc(std.ArrayList(u32), marked.len - first);
    defer {
        for (referrers) |*list| list.deinit(allocator);
        allocator.free(referrers);
    }
    for (referrers) |*list| list.* = .empty;
    for (set.excerpts[first..], first..) |excerpt, index| {
        for (excerpt.refs) |ref| {
            if (ref.target < first) {
                marked[index] = marked[index] or marked[ref.target];
            } else try referrers[ref.target - first].append(allocator, @intCast(index));
        }
        for (excerpt.symbolic_refs) |ref| {
            if (proc_symbols == .skip and ref.target == .proc) continue;
            const target = switch (ref.binding) {
                .local => |target| @as(?u32, target),
                .absent => null,
                .unresolved => switch (ref.target) {
                    .proc => |identity| by_proc.get(identity),
                    .rc_helper => |name| by_helper.get(name),
                },
            } orelse continue;
            if (target < first) {
                marked[index] = marked[index] or marked[target];
            } else try referrers[target - first].append(allocator, @intCast(index));
        }
    }
    var work = std.ArrayList(u32).empty;
    defer work.deinit(allocator);
    for (marked[first..], first..) |is_marked, index| if (is_marked) try work.append(allocator, @intCast(index));
    while (work.pop()) |index| {
        for (referrers[index - first].items) |referrer| {
            if (marked[referrer]) continue;
            marked[referrer] = true;
            try work.append(allocator, referrer);
        }
    }
}

/// Per excerpt of `set`, whether a splice of it would place code for a
/// procedure in `identities`: one of the excerpts it places is such a
/// procedure, or a stable reference of one names one. The caller owns the
/// result.
pub fn reachingIdentities(allocator: Allocator, set: *const Set, identities: anytype) Allocator.Error![]bool {
    const marked = try allocator.alloc(bool, set.excerpts.len);
    errdefer allocator.free(marked);
    for (set.excerpts, marked) |excerpt, *is_marked| {
        is_marked.* = switch (excerpt.kind) {
            .proc => |identity| identities.contains(identity),
            .rc_helper, .entrypoint, .message_pool_run, .branch_island => false,
        };
        for (excerpt.symbolic_refs) |ref| switch (ref.target) {
            .proc => |identity| if (identities.contains(identity)) {
                is_marked.* = true;
            },
            .rc_helper => {},
        };
    }
    try markReferrers(allocator, set, marked, .follow);
    return marked;
}

/// Per excerpt of `set`, whether a splice of it would place a line or a
/// location in a source file `present` does not mark, by the set's file
/// index. The caller owns the result. A procedure keeps its identity across
/// an edit of its module only when its identity names it by site, so a
/// procedure with lines in another version of a module is site-named code,
/// which a program taking an entry that refers to it lowers itself and a
/// splice never places through that reference.
pub fn reachingAbsentFiles(allocator: Allocator, set: *const Set, present: []const bool) Allocator.Error![]bool {
    const marked = try allocator.alloc(bool, set.excerpts.len);
    errdefer allocator.free(marked);
    for (set.excerpts, marked) |excerpt, *is_marked| {
        is_marked.* = excerpt.loc.hasLocation() and !present[excerpt.loc.fileIndex()];
        for (excerpt.lines) |line| {
            if (line.loc.hasLocation() and !present[line.loc.fileIndex()]) is_marked.* = true;
        }
    }
    try markReferrers(allocator, set, marked, .skip);
    return marked;
}

/// Place the closure of `roots` (every excerpt they reach through
/// references, transitively) from `set` into an open code generator, before
/// any of the program's own procedures compile. A procedure excerpt whose
/// identity this program declares registers as that procedure, so the
/// program's own compile skips it and every call to it is an ordinary
/// direct call; refcount helpers register by name so a later request for the
/// same helper reuses the spliced code. `placed` remembers which excerpts of
/// `set` are already in the buffer across calls.
pub fn splice(
    comptime CG: type,
    allocator: Allocator,
    codegen: *CG,
    set: *const Set,
    roots: []const u32,
    procs_by_identity: *const std.AutoHashMap(lir.ProcIdentity, lir.LIR.LirProcSpecId),
    placed: *std.AutoHashMap(u32, usize),
    data_out: *std.ArrayList(DataItem),
) SpliceError!void {
    // Closure in first-discovery order: deterministic for a deterministic
    // root order, and every target is placed before its references resolve.
    var order = std.ArrayList(u32).empty;
    defer order.deinit(allocator);
    var stack = std.ArrayList(u32).empty;
    defer stack.deinit(allocator);
    var seen = std.AutoHashMap(u32, void).init(allocator);
    defer seen.deinit();
    // A line names a version of a module by its content identity. The
    // receiving program's table has that version only when the module is
    // unchanged since the pack was written; a line of any other version
    // describes source this program does not have, so it is not emitted.
    const file_map = try allocator.alloc(?u32, set.source_files.len);
    defer allocator.free(file_map);
    for (set.source_files, file_map) |identity, *mapped| {
        mapped.* = for (0..codegen.store.sourceFileCount()) |file| {
            const candidate = codegen.store.sourceFileModuleIdentity(@intCast(file));
            if (std.mem.eql(u8, &candidate, &identity)) break @intCast(file);
        } else null;
    }
    for (roots) |root| try stack.append(allocator, root);
    while (stack.pop()) |index| {
        if (placed.contains(index)) continue;
        const gop = try seen.getOrPut(index);
        if (gop.found_existing) continue;
        // Another pack already spliced this excerpt: content names make
        // the code the same, so references resolve to the existing copy.
        const excerpt = set.excerpts[index];
        const existing: ?usize = switch (excerpt.kind) {
            .proc => |identity| codegen.splicedProcStart(identity),
            .rc_helper => |name| if (codegen.splicedHelperEntry(name)) |entry| entry - excerpt.entry else null,
            .entrypoint, .message_pool_run, .branch_island => null,
        };
        if (existing) |start| {
            try placed.putNoClobber(index, start);
            continue;
        }
        try order.append(allocator, index);
        const refs = set.excerpts[index].refs;
        var i = refs.len;
        while (i > 0) {
            i -= 1;
            try stack.append(allocator, refs[i].target);
        }
        // A pack may combine independent fragments. Stable references to
        // definitions in this pack participate in the same transitive closure.
        for (excerpt.symbolic_refs) |ref| {
            // A procedure of this program has its own code, compiled or
            // spliced as an entry of its own under the key it was served by;
            // a copy from this pack never stands in for it.
            switch (ref.target) {
                .proc => |identity| if (procs_by_identity.contains(identity)) continue,
                .rc_helper => {},
            }
            if (set.symbolicDefinition(ref)) |definition| try stack.append(allocator, definition);
        }
    }

    var carried = DataCollector{ .allocator = allocator };
    defer carried.deinit();
    for (order.items) |index| {
        const excerpt = set.excerpts[index];
        const kind: CG.CodeRegionKind = switch (excerpt.kind) {
            .proc => |identity| if (procs_by_identity.get(identity)) |proc_id| .{ .proc = proc_id } else .{ .spliced_proc = identity },
            .rc_helper => .spliced_helper,
            .entrypoint => |name| .{ .entrypoint = name },
            .message_pool_run => .{ .message_pool_run = 0 },
            .branch_island => .branch_island,
        };
        const start = try codegen.appendAssembledRegion(excerpt.code, kind, excerpt.entry, excerpt.frame);
        try appendMetadata(CG, codegen, excerpt, start, .{ .file_map = file_map }, null);
        switch (excerpt.kind) {
            .rc_helper => |name| try codegen.registerSplicedHelper(name, start + excerpt.entry),
            .proc => |identity| try codegen.registerSplicedProc(identity, start),
            .entrypoint, .message_pool_run, .branch_island => {},
        }
        try placed.putNoClobber(index, start);
        const before = carried.items.items.len;
        try carried.add(excerpt);
        try data_out.appendSlice(allocator, carried.items.items[before..]);
    }

    for (order.items) |index| {
        const excerpt = set.excerpts[index];
        const start = placed.get(index) orelse unreachable; // the placement loop above put every index in order
        for (excerpt.refs) |ref| {
            const target_start = placed.get(ref.target) orelse unreachable; // the traversal pushed every ref target, so each was placed as existing or appended to order
            const target_excerpt = set.excerpts[ref.target];
            const target: CG.CodeRefTarget = switch (target_excerpt.kind) {
                .proc => |identity| if (procs_by_identity.get(identity)) |proc_id| .{ .proc = proc_id } else .{ .offset = target_start + ref.delta },
                .rc_helper, .entrypoint, .message_pool_run, .branch_island => .{ .offset = target_start + ref.delta },
            };
            try codegen.patchAssembledRef(
                start + ref.site,
                switch (ref.form) {
                    .call => .call,
                    .addr => .addr,
                    .jump => .jump,
                },
                target,
                target_start + ref.delta,
            );
        }
    }
}

test "independent message pools preserve their targets across repeated excerpt assembly" {
    const allocator = std.testing.allocator;
    inline for (.{ RocTarget.x64linux, RocTarget.arm64linux }) |target| {
        const CG = LirCodeGenMod.LirCodeGen(abiOf(target));
        var store = lir.LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout.Store.init(allocator, .u64);
        defer layouts.deinit();
        var procs: [2]lir.LIR.LirProcSpecId = undefined; // Filled by addProcSpec before emission.
        for (&procs, [_][]const u8{ "first independent message", "second independent message" }, 0..) |*proc, message, index| {
            const text = try store.insertString(message);
            const body = try store.addCFStmt(.{ .crash = .{ .msg = .{ .literal = text } } }, .test_fixture);
            proc.* = try store.addProcSpec(.{
                .name = store.freshSyntheticSymbol(),
                .identity = lir.ProcIdentity.forTest(@intCast(index)),
                .args = .empty(),
                .body = .some(body),
                .ret_layout = .zst,
            }, .none);
        }
        var image = try CG.init(allocator, &store, &layouts, .{}, .default);
        defer image.deinit();
        var helpers = HelperKeys.init(allocator);
        defer helpers.deinit();
        for (procs) |proc| {
            var producer = try CG.init(allocator, &store, &layouts, .{}, .default);
            defer producer.deinit();
            var fragment = try compileProcFragment(CG, allocator, &producer, proc, store.getProcSpecs(), &layouts, &.{}, &.{});
            defer fragment.deinit();
            try append(CG, allocator, &image, &fragment.set, store.getProcSpecs(), &helpers);
        }
        try image.finishImage();
        var pools: usize = 0;
        for (image.codeRegions()) |region| {
            if (region.kind == .message_pool_run) pools += 1;
        }
        try std.testing.expectEqual(@as(usize, 2), pools);
        var fresh = try CG.init(allocator, &store, &layouts, .{}, .default);
        defer fresh.deinit();
        try verifyRoundTrip(CG, allocator, &image, &fresh, store.getProcSpecs(), &layouts, &.{});

        if (target == .arm64linux) {
            // With calls too far for a direct branch, the images hold the
            // same excerpts though not the same islands.
            var far = try CG.init(allocator, &store, &layouts, .{}, .default);
            defer far.deinit();
            far.codegen.branches.reach_limit = 64;
            for (procs) |proc| {
                var producer = try CG.init(allocator, &store, &layouts, .{}, .default);
                defer producer.deinit();
                var fragment = try compileProcFragment(CG, allocator, &producer, proc, store.getProcSpecs(), &layouts, &.{}, &.{});
                defer fragment.deinit();
                try append(CG, allocator, &far, &fragment.set, store.getProcSpecs(), &helpers);
            }
            try far.finishImage();
            try std.testing.expect(hasBranchIsland(CG, far.codeRegions()));
            var near = try CG.init(allocator, &store, &layouts, .{}, .default);
            defer near.deinit();
            try verifyRoundTrip(CG, allocator, &far, &near, store.getProcSpecs(), &layouts, &.{});
            try std.testing.expect(!hasBranchIsland(CG, near.codeRegions()));
        }
    }
}

test "excerpt local calls reserve veneers before later regions exceed reach" {
    const allocator = std.testing.allocator;
    inline for (.{ RocTarget.arm64linux, RocTarget.arm32musl }) |target| {
        const CG = LirCodeGenMod.LirCodeGen(abiOf(target));
        const is_arm32 = target == .arm32musl;
        var store = lir.LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout.Store.init(allocator, .u64);
        defer layouts.deinit();
        var image = try CG.init(allocator, &store, &layouts, .{}, .default);
        defer image.deinit();
        image.codegen.branches.reach_limit = 4096;
        const gap = @as([8192]u8, @splat(0));
        var set = Set{
            .arena = collections.SingleThreadArena.init(allocator),
            .excerpts = &.{
                .{
                    .kind = .{ .entrypoint = "" },
                    .code = if (is_arm32) "\xfe\xff\xff\xeb" else "\x00\x00\x00\x94",
                    .entry = 0,
                    .frame = null,
                    .refs = &.{.{ .site = 0, .form = .call, .target = 2, .delta = 0 }},
                    .relocations = &.{},
                    .data = &.{},
                },
                .{ .kind = .{ .entrypoint = "" }, .code = &gap, .entry = 0, .frame = null, .refs = &.{}, .relocations = &.{}, .data = &.{} },
                .{ .kind = .{ .entrypoint = "" }, .code = if (is_arm32) "\x1e\xff\x2f\xe1" else "\xc0\x03\x5f\xd6", .entry = 0, .frame = null, .refs = &.{}, .relocations = &.{}, .data = &.{} },
            },
        };
        defer set.deinit();
        var helpers = HelperKeys.init(allocator);
        defer helpers.deinit();
        try assemble(CG, allocator, &image, &set, &.{}, &helpers);
        try image.finishImage();
        const veneer = image.codeRefVeneer(0) orelse return error.TestUnexpectedResult;
        try std.testing.expect(veneer < image.codegen.branches.reach_limit);
        const bytes = image.getGeneratedCode();
        const branch = std.mem.readInt(u32, bytes[0..4], .little);
        try std.testing.expectEqual(if (is_arm32) 0xEB000000 | @as(u32, @intCast(veneer / 4 - 2)) else 0x94000000 | @as(u32, @intCast(veneer / 4)), branch);
        try std.testing.expectEqual(@as(?usize, bytes.len - 4), image.codegen.branches.sites.items[0].target);
        // The target is beyond the direct-call reach, not merely a nearby veneer.
        try std.testing.expect(bytes.len > gap.len);
    }
}

/// The instruction word at `at`.
fn testWord(bytes: []const u8, at: usize) u32 {
    return std.mem.readInt(u32, bytes[at..][0..4], .little);
}

/// Where control entering `bytes` through the branch at `site` ends up:
/// follow a direct branch, and through a veneer the address it computes,
/// checking that a `BR` there lands on a landing pad.
fn testBranchDestination(bytes: []const u8, site: usize) error{ TestUnexpectedResult, TestExpectedEqual }!usize {
    const word = testWord(bytes, site);
    try std.testing.expect(word >> 26 == 0b100101 or word >> 26 == 0b000101);
    const words: i26 = @bitCast(@as(u26, @truncate(word)));
    const at: usize = @intCast(@as(i64, @intCast(site)) + @as(i64, words) * 4);
    if (testWord(bytes, at) & 0x9F00001F != 0x10000010) return at; // not `ADR x16`
    const lo: u64 = @as(u16, @truncate(testWord(bytes, at + 4) >> 5));
    const hi: u64 = @as(u16, @truncate(testWord(bytes, at + 8) >> 5));
    const delta: i64 = @intCast(lo | hi << 16);
    const subtract = testWord(bytes, at + 12) >> 30 & 1 == 1;
    const target: usize = @intCast(if (subtract) @as(i64, @intCast(at)) - delta else @as(i64, @intCast(at)) + delta);
    switch (testWord(bytes, at + 16)) {
        0xD65F0200 => return target, // RET x16
        0xD61F0200 => { // BR x16
            try std.testing.expectEqual(@as(u32, 0xD503245F), testWord(bytes, target)); // BTI c
            return try testBranchDestination(bytes, target + 4);
        },
        else => return error.TestUnexpectedResult,
    }
}

test "a unit image records the branch from a call of a linked symbol to its stub" {
    const allocator = std.testing.allocator;
    const CG = LirCodeGenMod.LirCodeGen(abiOf(.arm64linux));
    var store = lir.LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout.Store.init(allocator, .u64);
    defer layouts.deinit();
    const filler = @as([8192]u8, @splat(0));
    var set = Set{
        .arena = collections.SingleThreadArena.init(allocator),
        .excerpts = &.{
            .{
                .kind = .{ .entrypoint = "caller" },
                .code = "\x00\x00\x00\x94\xc0\x03\x5f\xd6",
                .entry = 0,
                .frame = null,
                .refs = &.{},
                .relocations = &.{.{ .offset = 0, .name = "linked", .scope = .shared, .kind = .{ .function = .aarch64_call26 } }},
                .data = &.{},
            },
            .{ .kind = .{ .entrypoint = "filler" }, .code = &filler, .entry = 0, .frame = null, .refs = &.{}, .relocations = &.{}, .data = &.{} },
        },
    };
    defer set.deinit();
    var helpers = HelperKeys.init(allocator);
    defer helpers.deinit();
    var procs = std.AutoHashMap(lir.ProcIdentity, lir.LIR.LirProcSpecId).init(allocator);
    defer procs.deinit();

    var image = try CG.init(allocator, &store, &layouts, .{}, .default);
    defer image.deinit();
    image.codegen.branches.reach_limit = 4096;
    var placed = try assembleArranged(CG, allocator, &image, &set, &procs, &helpers);
    defer placed.deinit(allocator);
    try image.finishImage();

    var edges: std.ArrayList(@import("UnitImage.zig").CodeEdge) = .empty;
    defer edges.deinit(allocator);
    var stub_starts: std.ArrayList(u64) = .empty;
    defer stub_starts.deinit(allocator);
    try image.appendPlacedStubs(allocator, &edges, &stub_starts);
    try std.testing.expectEqual(@as(usize, 1), stub_starts.items.len);
    try std.testing.expectEqual(@as(usize, 1), edges.items.len);
    try std.testing.expectEqual(placed.starts[0], edges.items[0].site);
    try std.testing.expectEqual(stub_starts.items[0], edges.items[0].target);
    try std.testing.expectEqual(stub_starts.items[0], try testBranchDestination(image.getGeneratedCode(), placed.starts[0]));
}

test "an arranged image past the branch reach lands its far branches on stubs, and one within it has none" {
    const allocator = std.testing.allocator;
    const CG = LirCodeGenMod.LirCodeGen(abiOf(.arm64linux));
    var store = lir.LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout.Store.init(allocator, .u64);
    defer layouts.deinit();
    const first = lir.ProcIdentity.forTest(1);
    const last = lir.ProcIdentity.forTest(2);
    var last_name: [lir.ProcIdentity.symbol_name_len]u8 = undefined;
    const filler = @as([8192]u8, @splat(0));
    // Two procedures that call each other, by reference and by symbol, and
    // the second also itself.
    const bl = "\x00\x00\x00\x94";
    const ret = "\xc0\x03\x5f\xd6";
    var set = Set{
        .arena = collections.SingleThreadArena.init(allocator),
        .excerpts = &.{
            .{
                .kind = .{ .proc = first },
                .code = bl ++ bl ++ ret,
                .entry = 0,
                .frame = null,
                .refs = &.{.{ .site = 0, .form = .call, .target = 2, .delta = 0 }},
                .relocations = &.{.{ .offset = 4, .name = last.writeSymbolName(&last_name), .scope = .shared, .kind = .{ .function = .aarch64_call26 } }},
                .data = &.{},
            },
            .{ .kind = .{ .entrypoint = "filler" }, .code = &filler, .entry = 0, .frame = null, .refs = &.{}, .relocations = &.{}, .data = &.{} },
            .{
                .kind = .{ .proc = last },
                .code = bl ++ bl ++ ret,
                .entry = 0,
                .frame = null,
                .refs = &.{ .{ .site = 0, .form = .call, .target = 0, .delta = 0 }, .{ .site = 4, .form = .call, .target = 2, .delta = 0 } },
                .relocations = &.{},
                .data = &.{},
            },
        },
    };
    defer set.deinit();
    var helpers = HelperKeys.init(allocator);
    defer helpers.deinit();
    var procs = std.AutoHashMap(lir.ProcIdentity, lir.LIR.LirProcSpecId).init(allocator);
    defer procs.deinit();

    var near = try CG.init(allocator, &store, &layouts, .{}, .default);
    defer near.deinit();
    near.codegen.branches.reach_limit = 1 << 27;
    var near_placed = try assembleArranged(CG, allocator, &near, &set, &procs, &helpers);
    defer near_placed.deinit(allocator);
    try near.finishImage();
    // No byte is added, and the call by symbol stays the linker's.
    try std.testing.expectEqual(filler.len + 24, near.getGeneratedCode().len);
    try std.testing.expectEqual(@as(usize, 0), near.codegen.branches.landing_stubs.items.len);
    try std.testing.expectEqual(@as(usize, 0), near_placed.bound_calls.len);
    try std.testing.expectEqual(@as(usize, 1), near.getRelocations().len);

    var far = try CG.init(allocator, &store, &layouts, .{}, .default);
    defer far.deinit();
    far.codegen.branches.reach_limit = 4096;
    var far_placed = try assembleArranged(CG, allocator, &far, &set, &procs, &helpers);
    defer far_placed.deinit(allocator);
    try far.finishImage();
    const bytes = far.getGeneratedCode();
    const starts = far_placed.starts;
    try std.testing.expectEqual(@as(usize, 2), far.codegen.branches.landing_stubs.items.len);
    try std.testing.expectEqual(@as(usize, 1), far_placed.bound_calls.len);
    try std.testing.expectEqual(@as(usize, 0), far.getRelocations().len);
    try std.testing.expectEqual(starts[2], try testBranchDestination(bytes, starts[0]));
    try std.testing.expectEqual(starts[2], try testBranchDestination(bytes, starts[0] + 4));
    try std.testing.expectEqual(starts[0], try testBranchDestination(bytes, starts[2]));
    // Every far call lands on a stub, so none takes the unchecked branch.
    for (0..bytes.len / 4) |word| try std.testing.expect(testWord(bytes, word * 4) != 0xD65F0200);
    // The near call goes straight to its target.
    try std.testing.expectEqual(@as(u32, 0x97FFFFFF), testWord(bytes, starts[2] + 4));

    // A unit image follows a far call through its veneer and its target's
    // landing stub.
    const edges = far.codeRefEdges(starts[0], .call, starts[2]);
    try std.testing.expectEqual(@as(usize, 2), edges.slice().len);
    var stub_edges: std.ArrayList(@import("UnitImage.zig").CodeEdge) = .empty;
    defer stub_edges.deinit(allocator);
    var stub_starts: std.ArrayList(u64) = .empty;
    defer stub_starts.deinit(allocator);
    try far.appendPlacedStubs(allocator, &stub_edges, &stub_starts);
    const landing = for (stub_edges.items) |edge| {
        if (edge.target == starts[2]) break edge;
    } else return error.TestUnexpectedResult;
    try std.testing.expectEqual(landing.site - 4, edges.slice()[1].target);
}

test "an excerpt's early call to a linked symbol gets a stub within reach when a later local call is open" {
    const allocator = std.testing.allocator;
    var out_of_reach: usize = 0;
    inline for (.{ RocTarget.arm32musl, RocTarget.arm64linux }) |target| {
        const CG = LirCodeGenMod.LirCodeGen(abiOf(target));
        const is_arm32 = target == .arm32musl;
        const reset_call = if (is_arm32) "\xfe\xff\xff\xeb" else "\x00\x00\x00\x94";
        const ret = if (is_arm32) "\x1e\xff\x2f\xe1" else "\xc0\x03\x5f\xd6";
        var store = lir.LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout.Store.init(allocator, if (is_arm32) .u32 else .u64);
        defer layouts.deinit();
        var image = try CG.init(allocator, &store, &layouts, .{}, .default);
        defer image.deinit();
        const reach = 4096;
        image.codegen.branches.reach_limit = reach;
        // The first excerpt calls a linked symbol from its first word and the
        // third excerpt from its last. The second fits before the island the
        // later call needs, but carries the earlier one out of reach.
        const caller = reset_call ++ @as([2040]u8, @splat(0)) ++ reset_call;
        const gap = @as([3504]u8, @splat(0));
        const empty: Excerpt = .{ .kind = .{ .entrypoint = "" }, .code = ret, .entry = 0, .frame = null, .refs = &.{}, .relocations = &.{}, .data = &.{} };
        var first = empty;
        first.code = caller;
        first.refs = &.{.{ .site = 2044, .form = .call, .target = 2, .delta = 0 }};
        first.relocations = &.{.{ .offset = 0, .name = "linked", .scope = .shared, .kind = .{ .function = if (is_arm32) .arm32_call else .aarch64_call26 } }};
        var second = empty;
        second.code = &gap;
        var set = Set{ .arena = collections.SingleThreadArena.init(allocator), .excerpts = &.{ first, second, empty } };
        defer set.deinit();
        var helpers = HelperKeys.init(allocator);
        defer helpers.deinit();
        try assemble(CG, allocator, &image, &set, &.{}, &helpers);
        try image.finishImage();
        const stub = image.codegen.branches.extern_stubs.items[0];
        try std.testing.expectEqual(0, stub.call);
        const stub_start = image.getRelocations()[stub.address_relocation].linked_data.offset;
        if (stub_start >= reach) {
            std.debug.print("{s}: the call at 0 has its stub at {d}, reach {d}\n", .{ @tagName(target), stub_start, reach });
            out_of_reach += 1;
        }
    }
    try std.testing.expectEqual(0, out_of_reach);
}

test "excerpt combination owns all fields and rebases only local references" {
    try std.testing.checkAllAllocationFailures(std.testing.allocator, testCombineOwnership, .{});
}

test "excerpt prepared data captures only the reached closure" {
    try std.testing.checkAllAllocationFailures(std.testing.allocator, testPreparedData, .{});
}

test "a catalog borrowing its exports shares their bytes and keeps them until its last holder goes" {
    try std.testing.checkAllAllocationFailures(std.testing.allocator, testBorrowedCatalog, .{});
}

fn testBorrowedCatalog(allocator: Allocator) (ExtractError || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const Kept = struct {
        released: bool = false,
        fn release(context: *anyopaque) void {
            const self: *@This() = @ptrCast(@alignCast(context));
            self.released = true;
        }
    };
    var kept = Kept{};
    const constant = testExport("roc__d0", "constant payload bytes", &.{}, false);
    const keeper = try DataOwner.initKeeper(allocator, .{ .context = &kept, .release = Kept.release });
    var keeper_live = true;
    defer if (keeper_live) keeper.release();
    var prepared = try PreparedData.init(allocator, &.{}, &.{constant}, .{ .borrow = keeper }, &.{});
    var prepared_live = true;
    defer if (prepared_live) prepared.deinit();
    keeper.release();
    keeper_live = false;
    // The catalog's item is the export's bytes, which the catalog keeps.
    try std.testing.expectEqual(constant.bytes.ptr, prepared.items.get("roc__d0").?.item.bytes.ptr);
    try std.testing.expect(!kept.released);
    var arena = collections.SingleThreadArena.init(allocator);
    defer arena.deinit();
    const refs = [_]NamedRelocation{.{ .offset = 0, .name = "roc__d0", .scope = .program, .kind = .{ .data = .rel32 } }};
    const items = try captureData(allocator, arena.allocator(), &refs, &prepared);
    // A copy of the item's metadata still shares its bytes.
    const renamed = try copyData(arena.allocator(), items[0]);
    try std.testing.expectEqual(constant.bytes.ptr, renamed.bytes.ptr);
    const owners = try retainPayloadOwners(arena.allocator(), &.{renamed}, null);
    prepared.deinit();
    prepared_live = false;
    try std.testing.expect(!kept.released);
    releaseOwners(owners);
    try std.testing.expect(kept.released);
}

fn testPreparedData(allocator: Allocator) (ExtractError || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    var prepared = try PreparedData.init(allocator, &.{
        testExport("literal", "owned string", &.{}, false),
        testExport("unreferenced", "must not be carried", &.{}, false),
    }, &.{
        testExport("roc__d0", "placeholder", &.{}, false),
    }, .copy, &.{});
    var prepared_live = true;
    defer if (prepared_live) prepared.deinit();
    var arena = collections.SingleThreadArena.init(allocator);
    defer arena.deinit();
    const a = arena.allocator();
    // A slot the catalog does not carry is left for the image to bind.
    var refs = [_]NamedRelocation{
        .{ .offset = 0, .name = "literal", .scope = .shared, .kind = .{ .data = .rel32 } },
        .{ .offset = 4, .name = "roc__d1", .scope = .program, .kind = .{ .data = .rel32 } },
    };
    const items = try captureData(allocator, a, &refs, &prepared);
    const owners = try Set.retainOwners(a, &.{.{
        .kind = .{ .entrypoint = "" },
        .code = &.{},
        .entry = 0,
        .frame = null,
        .refs = &.{},
        .relocations = &refs,
        .data = items,
    }});
    defer for (owners) |owner| owner.release();
    prepared.deinit();
    prepared_live = false;
    try std.testing.expectEqual(@as(usize, 1), items.len);
    try std.testing.expectEqualStrings("literal", items[0].name);
    try std.testing.expectEqualStrings("owned string", items[0].bytes);
    try std.testing.expectEqualStrings("literal", refs[0].name);
}

test "excerpt metadata queues unresolved targets, preserves same-offset line order, and binds file domains" {
    const Recorder = struct {
        const Self = @This();
        refs: [2]SymbolicReference = undefined,
        lines: [2]LineEntry = undefined,
        refs_len: usize = 0,
        lines_len: usize = 0,
        proc_entry: usize = 0,
        veneer_site: usize = 0,
        veneer_offset: usize = 0,

        pub fn registerAssembledProc(self: *Self, _: lir.ProcIdentity, entry: usize) Allocator.Error!void {
            self.proc_entry = entry;
        }
        pub fn registerAssembledProcSource(_: *Self, _: lir.ProcIdentity, _: base.SourceLoc, _: []const u8) Allocator.Error!void {}
        pub fn registerSplicedHelper(_: *Self, _: []const u8, _: usize) Allocator.Error!void {}
        pub fn queueAssembledSymbolicRef(self: *Self, ref: SymbolicReference) Allocator.Error!void {
            self.refs[self.refs_len] = ref;
            self.refs_len += 1;
        }
        pub fn registerAssembledRefVeneer(self: *Self, site: usize, _: LirCodeGenMod.SymbolicRefForm, veneer: ?usize) Allocator.Error!void {
            self.veneer_site = site;
            self.veneer_offset = veneer orelse 0;
        }
        pub fn appendAssembledLineEntry(self: *Self, line: LineEntry) Allocator.Error!void {
            self.lines[self.lines_len] = line;
            self.lines_len += 1;
        }
        pub fn appendAssembledFailureSite(_: *Self, _: FailureSite) Allocator.Error!void {}
        pub fn internSymbolName(_: *Self, _: []const u8, _: SymbolTable.Scope) Allocator.Error!SymbolTable.Id {
            unreachable; // the excerpt has no relocations
        }
        pub fn appendAssembledRelocation(_: *Self, _: IndexedRelocation) Allocator.Error!void {}
        pub fn branchSiteCount(_: *const Self) usize {
            return 0;
        }
        pub fn orderBranchSitesFrom(_: *Self, _: usize) void {}
    };
    var recorder = Recorder{};
    const excerpt = Excerpt{
        .kind = .{ .proc = lir.ProcIdentity.forTest(1) },
        .code = "code",
        .entry = 1,
        .frame = null,
        .refs = &.{.{ .site = 2, .form = .call, .target = 0, .delta = 1, .veneer = .some(3) }},
        .symbolic_refs = &.{
            .{ .site = 0, .form = .call, .target = .{ .proc = lir.ProcIdentity.forTest(2) }, .veneer = 3 },
            .{ .site = 1, .form = .addr, .target = .{ .rc_helper = "unemitted" } },
        },
        .lines = &.{
            .{ .offset = 0, .loc = .{ .file = .some(3), .line = 10, .column = 1 }, .region = base.Region.zero() },
            .{ .offset = 0, .loc = .{ .file = .some(3), .line = 11, .column = 2 }, .region = base.Region.zero() },
        },
        .relocations = &.{},
        .data = &.{},
    };
    try appendMetadata(Recorder, &recorder, excerpt, 100, .same_domain, null);
    try std.testing.expectEqual(@as(usize, 101), recorder.proc_entry);
    try std.testing.expectEqual(@as(u32, 100), recorder.refs[0].site);
    try std.testing.expectEqual(@as(?u32, 103), recorder.refs[0].veneer);
    try std.testing.expectEqualDeep(excerpt.symbolic_refs[0].target, recorder.refs[0].target);
    try std.testing.expectEqualStrings("unemitted", recorder.refs[1].target.rc_helper);
    try std.testing.expectEqual(@as(usize, 102), recorder.veneer_site);
    try std.testing.expectEqual(@as(usize, 103), recorder.veneer_offset);
    for (excerpt.lines, recorder.lines[0..recorder.lines_len]) |original, rebased| {
        try std.testing.expectEqual(@as(u32, 100), rebased.offset);
        try std.testing.expectEqualDeep(original.loc, rebased.loc);
    }
    // A pack's file 3 is the receiving program's file 1.
    var persistent = Recorder{};
    try appendMetadata(Recorder, &persistent, excerpt, 100, .{ .file_map = &.{ null, null, null, 1 } }, null);
    try std.testing.expectEqual(@as(usize, 2), persistent.lines_len);
    for (excerpt.lines, persistent.lines[0..persistent.lines_len]) |original, rebound| {
        try std.testing.expectEqual(@as(u32, 1), rebound.loc.fileIndex());
        try std.testing.expectEqual(original.loc.line, rebound.loc.line);
        try std.testing.expectEqual(original.loc.column, rebound.loc.column);
    }
    try std.testing.expectEqual(@as(usize, 2), persistent.refs_len);
}

fn testCombineOwnership(allocator: Allocator) (Allocator.Error || error{TestExpectedEqual})!void {
    const source = Set{
        .arena = collections.SingleThreadArena.init(allocator),
        .excerpts = &.{.{
            .kind = .{ .rc_helper = "helper" },
            .code = "code",
            .entry = 1,
            .frame = null,
            .refs = &.{.{ .site = 0, .form = .addr, .target = 0, .delta = 1 }},
            .symbolic_refs = &.{
                .{ .site = 1, .form = .call, .target = .{ .rc_helper = "other" } },
                .{ .site = 2, .form = .addr, .target = .{ .proc = lir.ProcIdentity.forTest(4) } },
            },
            .lines = &.{
                .{ .offset = 0, .loc = .{ .file = .some(0), .line = 3, .column = 2 }, .region = base.Region.zero() },
                .{ .offset = 0, .loc = .{ .file = .some(0), .line = 4, .column = 5 }, .region = base.Region.zero() },
            },
            .relocations = &.{.{ .offset = 0, .name = "external", .scope = .shared, .kind = .{ .function = .x86_call_rel32 } }},
            .data = &.{.{
                .name = "data",
                .bytes = "contents",
                .alignment = 8,
                .symbol_offset = 0,
                .relocations = &.{.{ .offset = 0, .name = "pointer", .addend = 2, .function = true }},
            }},
        }},
        .source_files = &.{@as([32]u8, @splat(7))},
    };
    var copy = try combine(allocator, &.{&source});
    var copy_live = true;
    defer if (copy_live) copy.deinit();
    var combined = try combine(allocator, &.{ &copy, &copy });
    defer combined.deinit();
    copy.deinit();
    copy_live = false;
    try std.testing.expectEqualDeep(source.excerpts[0], combined.excerpts[0]);
    try std.testing.expectEqual(@as(u32, 1), combined.excerpts[1].refs[0].target);
    try std.testing.expectEqualDeep(source.excerpts[0].symbolic_refs, combined.excerpts[1].symbolic_refs);
    try std.testing.expectEqualDeep(source.excerpts[0].lines, combined.excerpts[1].lines);
    try std.testing.expectEqualDeep(source.excerpts[0].data, combined.excerpts[1].data);
    try std.testing.expectEqualDeep(source.source_files, combined.source_files);
}

fn testExport(name: []const u8, bytes: []const u8, relocations: []const lir.Program.StaticDataRelocation, is_exported: bool) lir.Program.StaticDataExport {
    return .{
        .symbol_name = name,
        .bytes = bytes,
        .alignment = 8,
        .is_global = false,
        .is_exported = is_exported,
        .relocations = relocations,
    };
}

test "distinct constants of equal content keep their own names, and so do the constants naming them" {
    const allocator = std.testing.allocator;
    const to_first = [_]DataRelocation{.{ .offset = 0, .name = "roc__d1_1", .addend = 0, .function = false }};
    const to_second = [_]DataRelocation{.{ .offset = 0, .name = "roc__d2_1", .addend = 0, .function = false }};
    for ([_]bool{ false, true }) |distinct_nodes| {
        var first = testItem("roc__d1_1", "contents", &.{}, true);
        first.distinct = if (distinct_nodes) @fromBackingInt(1) else null;
        var second = testItem("roc__d2_1", "contents", &.{}, true);
        second.distinct = if (distinct_nodes) @fromBackingInt(2) else null;
        const items = [_]DataItem{ first, second, testItem("roc__d1", "pointer!", &to_first, true), testItem("roc__d2", "pointer!", &to_second, true) };
        var names = try ContentNames.initItems(allocator, &items);
        defer names.deinit();
        try std.testing.expectEqual(!distinct_nodes, std.mem.eql(u8, names.of("roc__d1_1"), names.of("roc__d2_1")));
        try std.testing.expectEqual(!distinct_nodes, std.mem.eql(u8, names.of("roc__d1"), names.of("roc__d2")));

        var arena = std.heap.ArenaAllocator.init(allocator);
        defer arena.deinit();
        var collected = DistinctData{ .arena = arena.allocator() };
        try collected.collect(&names);
        try collected.collect(&names);
        const data = try collected.toOwnedSlice();
        try std.testing.expectEqual(@as(usize, if (distinct_nodes) 2 else 0), data.len);
        for (data) |datum| try std.testing.expectEqualStrings(names.of(if (@backingInt(datum.id) == 1) "roc__d1_1" else "roc__d2_1"), datum.name);
    }
}

fn testItem(name: []const u8, bytes: []const u8, relocations: []const DataRelocation, program_local_name: bool) DataItem {
    return .{ .name = name, .bytes = bytes, .alignment = 8, .symbol_offset = 0, .relocations = relocations, .program_local_name = program_local_name };
}

fn testReloc(offset: u32, name: []const u8, addend: i64) DataRelocation {
    return .{ .offset = offset, .name = name, .addend = addend, .function = false };
}

/// A set whose one excerpt carries `data`; the set owns nothing.
fn testDataSet(storage: *[1]Excerpt, data: []const DataItem) Set {
    storage[0] = .{ .kind = .{ .entrypoint = "" }, .code = &.{}, .entry = 0, .frame = null, .refs = &.{}, .relocations = &.{}, .data = data };
    return .{ .arena = collections.SingleThreadArena.init(std.testing.allocator), .excerpts = storage };
}

test "constants are named by content across programs, through cycles, and never when host-visible" {
    const testing = std.testing;

    // Program one: a cycle between the first two constants, a leaf, and a
    // host-visible export that points at the leaf.
    const one = [_]DataItem{
        testItem("roc__d0", &@as([16]u8, @splat('\x00')), &.{testReloc(8, "roc__d0_1", 0)}, true),
        testItem("roc__d0_1", &@as([16]u8, @splat('\x00')), &.{ testReloc(0, "roc__d0", 0), testReloc(8, "roc__d0_2", 4) }, true),
        testItem("roc__d0_2", "leaf", &.{}, true),
        testItem("roc__answer", &@as([8]u8, @splat('\x00')), &.{testReloc(0, "roc__d0_2", 0)}, false),
    };
    // Program two: the same graph under other names and another order.
    const two = [_]DataItem{
        testItem("roc__d7_2", "leaf", &.{}, true),
        testItem("roc__d7", &@as([16]u8, @splat('\x00')), &.{testReloc(8, "roc__d7_1", 0)}, true),
        testItem("roc__d7_1", &@as([16]u8, @splat('\x00')), &.{ testReloc(0, "roc__d7", 0), testReloc(8, "roc__d7_2", 4) }, true),
    };

    var storage_one: [1]Excerpt = undefined;
    const set_one = testDataSet(&storage_one, &one);
    var names_one = try ContentNames.init(testing.allocator, &set_one);
    defer names_one.deinit();
    const one_root = names_one.of("roc__d0");
    const one_node = names_one.of("roc__d0_1");
    const one_leaf = names_one.of("roc__d0_2");
    var storage_two: [1]Excerpt = undefined;
    const set_two = testDataSet(&storage_two, &two);
    var names_two = try ContentNames.init(testing.allocator, &set_two);
    defer names_two.deinit();

    try testing.expectEqualStrings("roc__answer", names_one.of("roc__answer"));
    try testing.expect(std.mem.startsWith(u8, one_root, content_data_prefix));
    try testing.expectEqualStrings(one_root, names_two.of("roc__d7"));
    try testing.expectEqualStrings(one_node, names_two.of("roc__d7_1"));
    try testing.expectEqualStrings(one_leaf, names_two.of("roc__d7_2"));
    try testing.expect(!std.mem.eql(u8, one_root, one_node));
    // Names outside the carried data keep their own spelling.
    try testing.expectEqualStrings("roc__pelsewhere", names_one.of("roc__pelsewhere"));

    // A different leaf changes every name that reaches it.
    const three = [_]DataItem{
        testItem("roc__d0", &@as([16]u8, @splat('\x00')), &.{testReloc(8, "roc__d0_1", 0)}, true),
        testItem("roc__d0_1", &@as([16]u8, @splat('\x00')), &.{ testReloc(0, "roc__d0", 0), testReloc(8, "roc__d0_2", 4) }, true),
        testItem("roc__d0_2", "LEAF", &.{}, true),
    };
    var storage_three: [1]Excerpt = undefined;
    const set_three = testDataSet(&storage_three, &three);
    var names_three = try ContentNames.init(testing.allocator, &set_three);
    defer names_three.deinit();
    try testing.expect(!std.mem.eql(u8, one_root, names_three.of("roc__d0")));
    // The leaf's program-local name is the same in both programs, and its
    // content name is not.
    try testing.expect(!std.mem.eql(u8, one_leaf, names_three.of("roc__d0_2")));
}

test "a cycle names its constants the same however many copies of it a program holds" {
    const testing = std.testing;
    const blank = &@as([8]u8, @splat('\x00'));

    // One program ties the cycle between two constants. Another holds a third
    // that leads into the cycle and is a copy of one of its members.
    const tied = [_]DataItem{
        testItem("roc__d0", "a" ++ blank, &.{testReloc(1, "roc__d1", 0)}, true),
        testItem("roc__d1", "b" ++ blank, &.{testReloc(1, "roc__d0", 0)}, true),
    };
    const rolled_out = [_]DataItem{
        testItem("roc__d2", "a" ++ blank, &.{testReloc(1, "roc__d1", 0)}, true),
        testItem("roc__d1", "b" ++ blank, &.{testReloc(1, "roc__d0", 0)}, true),
        testItem("roc__d0", "a" ++ blank, &.{testReloc(1, "roc__d1", 0)}, true),
    };
    var tied_names = try ContentNames.initItems(testing.allocator, &tied);
    defer tied_names.deinit();
    var rolled_out_names = try ContentNames.initItems(testing.allocator, &rolled_out);
    defer rolled_out_names.deinit();

    try testing.expect(!std.mem.eql(u8, tied_names.of("roc__d0"), tied_names.of("roc__d1")));
    try testing.expectEqualStrings(tied_names.of("roc__d0"), rolled_out_names.of("roc__d0"));
    try testing.expectEqualStrings(tied_names.of("roc__d0"), rolled_out_names.of("roc__d2"));
    try testing.expectEqualStrings(tied_names.of("roc__d1"), rolled_out_names.of("roc__d1"));
}

test "naming constants that all point at one another visits each a fixed number of times" {
    const testing = std.testing;
    // Unfolding this cycle from any one constant doubles at every step, so
    // naming finishes only if each constant is described once.
    const count = 64;
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    const items = try a.alloc(DataItem, count);
    const names = try a.alloc([]const u8, count);
    for (names, 0..) |*name, index| name.* = try std.fmt.allocPrint(a, "roc__d{d}", .{index});
    for (items, 0..) |*item, index| {
        const bytes = try a.alloc(u8, 17);
        @memset(bytes, 0);
        bytes[16] = @intCast(index);
        const relocations = try a.alloc(DataRelocation, 2);
        relocations[0] = testReloc(0, names[(index + 1) % count], 0);
        relocations[1] = testReloc(8, names[(index + 2) % count], 0);
        item.* = testItem(names[index], bytes, relocations, true);
    }
    var content = try ContentNames.initItems(testing.allocator, items);
    defer content.deinit();
    var content_names = std.StringHashMap(void).init(testing.allocator);
    defer content_names.deinit();
    for (names) |name| try content_names.put(content.of(name), {});
    try testing.expectEqual(@as(usize, count), content_names.count());
}

test "combined sets keep the program-local constants of each set apart" {
    const allocator = std.testing.allocator;
    // Two programs each named a different constant `roc__d0`, and each
    // program's procedure reads its own.
    var first_relocations = [_]NamedRelocation{.{ .offset = 0, .name = "roc__d0", .scope = .program, .kind = .{ .data = .rel32 } }};
    var second_relocations = [_]NamedRelocation{.{ .offset = 0, .name = "roc__d0", .scope = .program, .kind = .{ .data = .rel32 } }};
    const first_data = [_]DataItem{testItem("roc__d0", "first constant", &.{}, true)};
    const second_data = [_]DataItem{testItem("roc__d0", "second constant", &.{}, true)};
    const first = Set{
        .arena = collections.SingleThreadArena.init(allocator),
        .excerpts = &.{.{ .kind = .{ .proc = lir.ProcIdentity.forTest(1) }, .code = "\x00\x00\x00\x00", .entry = 0, .frame = null, .refs = &.{}, .relocations = &first_relocations, .data = &first_data }},
    };
    const second = Set{
        .arena = collections.SingleThreadArena.init(allocator),
        .excerpts = &.{.{ .kind = .{ .proc = lir.ProcIdentity.forTest(2) }, .code = "\x00\x00\x00\x00", .entry = 0, .frame = null, .refs = &.{}, .relocations = &second_relocations, .data = &second_data }},
    };
    var combined = try combineDistinct(allocator, &.{ &first, &second });
    defer combined.deinit();
    try std.testing.expectEqual(@as(usize, 2), combined.excerpts.len);
    for (combined.excerpts, [_][]const u8{ "first constant", "second constant" }) |excerpt, bytes| {
        try std.testing.expectEqualStrings(bytes, excerpt.data[0].bytes);
        try std.testing.expect(!excerpt.data[0].program_local_name);
        try std.testing.expectEqualStrings(excerpt.data[0].name, excerpt.relocations[0].name);
        try std.testing.expectEqual(SymbolScope.shared, excerpt.relocations[0].scope);
    }
    try std.testing.expect(!std.mem.eql(u8, combined.excerpts[0].data[0].name, combined.excerpts[1].data[0].name));
}

test "an object pack names each constant as the datum anchored at its first byte" {
    const testing = std.testing;
    const Export = lir.Program.StaticDataExport;
    const Relocation = lir.Program.StaticDataRelocation;
    const zeros = @as([16]u8, @splat('\x00'));
    const leaf = "\x00\x00\x00\x00\x00\x00\x00\x00leaf!!!!";

    // A parent points at a leaf whose symbol sits 8 bytes in.
    const to_inner = [_]Relocation{.{ .offset = 0, .target_symbol_name = "roc__d0_1", .target = .{ .data_symbol = @fromBackingInt(1) } }};
    const inner = [_]Export{
        .{ .symbol_name = "roc__d0", .bytes = &zeros, .alignment = 8, .is_exported = false, .relocations = &to_inner },
        .{ .symbol_name = "roc__d0_1", .bytes = leaf, .symbol_offset = 8, .alignment = 8, .is_exported = false },
        .{ .symbol_name = "roc__answer", .bytes = &zeros, .alignment = 8, .relocations = &to_inner },
    };
    // The same memory, with the leaf's symbol at its first byte and the
    // parent's pointer 8 bytes past it.
    const to_start = [_]Relocation{.{ .offset = 0, .target_symbol_name = "roc__d3_1", .target = .{ .data_symbol = @fromBackingInt(1) }, .addend = 8 }};
    const start = [_]Export{
        .{ .symbol_name = "roc__d3", .bytes = &zeros, .alignment = 8, .is_exported = false, .relocations = &to_start },
        .{ .symbol_name = "roc__d3_1", .bytes = leaf, .alignment = 8, .is_exported = false },
    };
    // A parent pointing at the leaf's first byte instead.
    const to_leaf_start = [_]Relocation{.{ .offset = 0, .target_symbol_name = "roc__d5_1", .target = .{ .data_symbol = @fromBackingInt(1) } }};
    const other = [_]Export{
        .{ .symbol_name = "roc__d5", .bytes = &zeros, .alignment = 8, .is_exported = false, .relocations = &to_leaf_start },
        .{ .symbol_name = "roc__d5_1", .bytes = leaf, .alignment = 8, .is_exported = false },
    };

    var inner_names = try ContentNames.initObjectData(testing.allocator, &inner);
    defer inner_names.deinit();
    var start_names = try ContentNames.initObjectData(testing.allocator, &start);
    defer start_names.deinit();
    var other_names = try ContentNames.initObjectData(testing.allocator, &other);
    defer other_names.deinit();

    try testing.expect(std.mem.startsWith(u8, inner_names.of("roc__d0"), content_data_prefix));
    try testing.expectEqualStrings(inner_names.of("roc__d0"), start_names.of("roc__d3"));
    try testing.expectEqualStrings(inner_names.of("roc__d0_1"), start_names.of("roc__d3_1"));
    try testing.expect(!std.mem.eql(u8, inner_names.of("roc__d0"), other_names.of("roc__d5")));
    try testing.expectEqualStrings("roc__answer", inner_names.of("roc__answer"));

    // A constant anchored at its first byte is named as a dev pack names it.
    var storage: [1]Excerpt = undefined;
    const items = [_]DataItem{
        testItem("roc__d5", &zeros, &.{testReloc(0, "roc__d5_1", 0)}, true),
        testItem("roc__d5_1", leaf, &.{}, true),
    };
    const set = testDataSet(&storage, &items);
    var dev_names = try ContentNames.init(testing.allocator, &set);
    defer dev_names.deinit();
    try testing.expectEqualStrings(dev_names.of("roc__d5"), other_names.of("roc__d5"));
}

fn testProc(id: u8, code: []const u8, refs: []const Reference, symbolic_refs: []const SymbolicReference, relocations: []const NamedRelocation, data: []const DataItem) Excerpt {
    return .{
        .kind = .{ .proc = lir.ProcIdentity.forTest(id) },
        .code = code,
        .entry = 0,
        .frame = .{ .prologue_size = 1, .stack_alloc = 0, .frame_size = 0, .callee_saved_mask = 0, .epilogue_offset = 1, .uses_frame_pointer = true, .marks = &.{} },
        .refs = refs,
        .symbolic_refs = symbolic_refs,
        .relocations = relocations,
        .data = data,
    };
}

test "a arranged image does not depend on excerpt order or on what a program named its constants" {
    const allocator = std.testing.allocator;
    // One program placed the pool run and helper first and named its
    // constant `roc__d5`; another placed them last and named the same
    // constant `roc__d9`.
    const one_data = [_]DataItem{testItem("roc__d5", "constant", &.{}, true)};
    const two_data = [_]DataItem{testItem("roc__d9", "constant", &.{}, true)};
    const one_relocations = [_]NamedRelocation{.{ .offset = 1, .name = "roc__d5", .scope = .program, .kind = .{ .data = .rel32 } }};
    const two_relocations = [_]NamedRelocation{.{ .offset = 1, .name = "roc__d9", .scope = .program, .kind = .{ .data = .rel32 } }};
    const helper: Excerpt = .{ .kind = .{ .rc_helper = "roc__rc_decref_x" }, .code = "\xeb\x00\xc3", .entry = 2, .frame = null, .refs = &.{}, .relocations = &.{}, .data = &.{} };
    const pool: Excerpt = .{ .kind = .message_pool_run, .code = "message", .entry = 0, .frame = null, .refs = &.{}, .relocations = &.{}, .data = &.{} };
    const one = Set{
        .arena = collections.SingleThreadArena.init(allocator),
        .excerpts = &.{
            pool,
            helper,
            testProc(2, "\x02\x02\x02\x02", &.{.{ .site = 0, .form = .addr, .target = 0, .delta = 3 }}, &.{}, &.{}, &.{}),
            testProc(1, "\x01\x01\x01\x01", &.{.{ .site = 0, .form = .call, .target = 2, .delta = 0 }}, &.{.{ .site = 2, .form = .call, .target = .{ .rc_helper = "roc__rc_decref_x" } }}, &one_relocations, &one_data),
        },
    };
    const two = Set{
        .arena = collections.SingleThreadArena.init(allocator),
        .excerpts = &.{
            testProc(1, "\x01\x01\x01\x01", &.{.{ .site = 0, .form = .call, .target = 1, .delta = 0 }}, &.{.{ .site = 2, .form = .call, .target = .{ .rc_helper = "roc__rc_decref_x" } }}, &two_relocations, &two_data),
            testProc(2, "\x02\x02\x02\x02", &.{.{ .site = 0, .form = .addr, .target = 3, .delta = 3 }}, &.{}, &.{}, &.{}),
            helper,
            pool,
        },
    };
    var first = try arrange(allocator, &one, &.{});
    defer first.deinit();
    var second = try arrange(allocator, &two, &.{});
    defer second.deinit();
    // Procedures by identity, the pool run right after the procedure
    // addressing it, then helpers.
    try std.testing.expectEqual(@as(usize, 4), first.set.excerpts.len);
    const proc_one: usize = if (std.meta.eql(first.set.excerpts[0].kind, Kind{ .proc = lir.ProcIdentity.forTest(1) })) 0 else 2;
    const proc_two: usize = if (proc_one == 0) 1 else 0;
    try std.testing.expectEqual(lir.ProcIdentity.forTest(1), first.set.excerpts[proc_one].kind.proc);
    try std.testing.expectEqual(lir.ProcIdentity.forTest(2), first.set.excerpts[proc_two].kind.proc);
    try std.testing.expect(first.set.excerpts[proc_two + 1].kind == .message_pool_run);
    try std.testing.expect(first.set.excerpts[3].kind == .rc_helper);
    try std.testing.expect(std.mem.lessThan(u8, &first.set.excerpts[@min(proc_one, proc_two)].kind.proc.bytes, &first.set.excerpts[@max(proc_one, proc_two)].kind.proc.bytes));
    for (first.set.excerpts, second.set.excerpts) |lhs, rhs| {
        try std.testing.expectEqualDeep(lhs.kind, rhs.kind);
        try std.testing.expectEqualSlices(u8, lhs.code, rhs.code);
        try std.testing.expectEqualDeep(lhs.refs, rhs.refs);
        try std.testing.expectEqual(lhs.relocations.len, rhs.relocations.len);
        for (lhs.relocations, rhs.relocations) |l, r| {
            try std.testing.expectEqualStrings(l.name, r.name);
            try std.testing.expectEqual(l.scope, r.scope);
        }
    }
    try std.testing.expectEqual(lir.ProcIdentity.forTest(2), first.set.excerpts[first.set.excerpts[proc_one].refs[0].target].kind.proc);
    try std.testing.expect(first.set.excerpts[first.set.excerpts[proc_two].refs[0].target].kind == .message_pool_run);
    // The constant is one symbol under its content name in both.
    try std.testing.expectEqual(@as(usize, 1), first.data.len);
    try std.testing.expectEqualStrings(first.data[0].item.name, second.data[0].item.name);
    try std.testing.expect(std.mem.startsWith(u8, first.data[0].item.name, content_data_prefix));
    try std.testing.expectEqualStrings(first.data[0].item.name, first.set.excerpts[proc_one].relocations[0].name);
    try std.testing.expectEqual(SymbolScope.shared, first.set.excerpts[proc_one].relocations[0].scope);
}

test "a host-visible constant keeps its name in a arranged image while the constants it names are named by content" {
    const allocator = std.testing.allocator;
    const exported = [_]DataItem{
        testItem("roc__answer", &@as([8]u8, @splat('\x00')), &.{testReloc(0, "roc__d3", 0)}, false),
        testItem("roc__d3", "leaf", &.{}, true),
    };
    const set = Set{ .arena = collections.SingleThreadArena.init(allocator), .excerpts = &.{} };
    var image = try arrange(allocator, &set, &exported);
    defer image.deinit();
    try std.testing.expectEqual(@as(usize, 2), image.data.len);
    var answer: ?ArrangedDatum = null;
    var leaf: ?ArrangedDatum = null;
    for (image.data) |datum| {
        if (std.mem.eql(u8, datum.item.name, "roc__answer")) answer = datum else leaf = datum;
    }
    try std.testing.expect(answer.?.host_visible);
    try std.testing.expect(!leaf.?.host_visible);
    try std.testing.expect(std.mem.startsWith(u8, leaf.?.item.name, content_data_prefix));
    try std.testing.expectEqualStrings(leaf.?.item.name, answer.?.item.relocations[0].name);
}

test "an image keeps only the code its roots reach" {
    const allocator = std.testing.allocator;
    // The root calls a procedure, names a constant whose function pointer
    // reaches another, and calls a helper by name; one procedure nothing
    // reaches is a lambda-set member lowered only for a spliced entry.
    const pointed = try lir.ProcIdentity.forTest(4).symbolName(allocator);
    defer allocator.free(pointed);
    const pointer = [_]DataRelocation{.{ .offset = 0, .name = pointed, .addend = 0, .function = true }};
    const constant = [_]DataItem{.{ .name = "roc__d1", .bytes = &@as([8]u8, @splat('\x00')), .alignment = 8, .symbol_offset = 0, .relocations = &pointer, .program_local_name = true }};
    const root_relocations = [_]NamedRelocation{.{ .offset = 1, .name = "roc__d1", .scope = .program, .kind = .{ .data = .rel32 } }};
    var catalog = try PreparedData.init(allocator, &.{}, &.{}, .copy, &constant);
    defer catalog.deinit();
    const set = Set{
        .arena = collections.SingleThreadArena.init(allocator),
        .excerpts = &.{
            testProc(1, "\x01\x01\x01\x01", &.{.{ .site = 0, .form = .call, .target = 1, .delta = 0 }}, &.{.{ .site = 2, .form = .call, .target = .{ .rc_helper = "roc__rc_decref_x" } }}, &root_relocations, &constant),
            testProc(2, "\x02\x02\x02\x02", &.{}, &.{}, &.{}, &.{}),
            testProc(3, "\x03\x03\x03\x03", &.{}, &.{}, &.{}, &.{}),
            testProc(4, "\x04\x04\x04\x04", &.{}, &.{}, &.{}, &.{}),
            .{ .kind = .{ .rc_helper = "roc__rc_decref_x" }, .code = "\xeb\x00\xc3", .entry = 2, .frame = null, .refs = &.{}, .relocations = &.{}, .data = &.{} },
        },
        // The kept set owns its copy of the file table too.
        .source_files = &.{@as([32]u8, @splat(1))},
    };
    var aliases = std.StringHashMap([]const u8).init(allocator);
    defer aliases.deinit();
    var kept = try retainReachable(allocator, &set, &catalog, .{
        .procs = &.{lir.ProcIdentity.forTest(1)},
        .data = &.{},
        .helper_aliases = &aliases,
    });
    defer kept.deinit();
    try std.testing.expectEqual(@as(usize, 4), kept.excerpts.len);
    for (kept.excerpts) |excerpt| switch (excerpt.kind) {
        .proc => |identity| try std.testing.expect(!std.meta.eql(identity, lir.ProcIdentity.forTest(3))),
        .rc_helper, .entrypoint, .message_pool_run, .branch_island => {},
    };
    try std.testing.expectEqual(lir.ProcIdentity.forTest(2), kept.excerpts[kept.excerpts[0].refs[0].target].kind.proc);
}

test "a splice reaches a procedure through references and stable references" {
    const allocator = std.testing.allocator;
    const set = Set{
        .arena = collections.SingleThreadArena.init(allocator),
        .excerpts = &.{
            testProc(1, "\x01\x01\x01\x01", &.{.{ .site = 0, .form = .call, .target = 1, .delta = 0 }}, &.{}, &.{}, &.{}),
            testProc(2, "\x02\x02\x02\x02", &.{}, &.{.{ .site = 0, .form = .call, .target = .{ .proc = lir.ProcIdentity.forTest(3) } }}, &.{}, &.{}),
            testProc(3, "\x03\x03\x03\x03", &.{}, &.{}, &.{}, &.{}),
            testProc(4, "\x04\x04\x04\x04", &.{}, &.{}, &.{}, &.{}),
        },
    };
    var linked = std.AutoHashMapUnmanaged(lir.ProcIdentity, u32).empty;
    defer linked.deinit(allocator);
    try linked.put(allocator, lir.ProcIdentity.forTest(3), 0);
    const reaching = try reachingIdentities(allocator, &set, &linked);
    defer allocator.free(reaching);
    try std.testing.expectEqualSlices(bool, &.{ true, true, true, false }, reaching);

    // A procedure with lines in a file the program lacks is site-named code,
    // which the program lowers itself, so a stable reference to it places
    // nothing; a reference into the pack does.
    var lined = [_]Excerpt{ set.excerpts[0], set.excerpts[1], set.excerpts[2], set.excerpts[3] };
    lined[2].lines = &.{.{ .offset = 0, .loc = .{ .file = .some(1), .line = 3, .column = 1 }, .region = base.Region.zero() }};
    lined[3].loc = .{ .file = .some(0), .line = 1, .column = 1 };
    const lined_set = Set{ .arena = collections.SingleThreadArena.init(allocator), .excerpts = &lined };
    const absent = try reachingAbsentFiles(allocator, &lined_set, &.{ true, false });
    defer allocator.free(absent);
    try std.testing.expectEqualSlices(bool, &.{ false, false, true, false }, absent);
    lined[1].lines = lined[2].lines;
    const reached = try reachingAbsentFiles(allocator, &lined_set, &.{ true, false });
    defer allocator.free(reached);
    try std.testing.expectEqualSlices(bool, &.{ true, true, true, false }, reached);
}

test "excerpt catalog sharing survives copying and renaming without changing its source" {
    var deterministic = collections.DeterministicAllocator.init(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(deterministic.allocator(), testSharedCatalog, .{});
}

fn testSharedCatalog(allocator: Allocator) (ExtractError || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const relocations = [_]DataRelocation{
        .{ .offset = 0, .name = "leaf", .addend = 0, .function = false },
        .{ .offset = 8, .name = "code", .addend = 0, .function = true },
        .{ .offset = 16, .name = "external", .addend = 0, .function = false, .external = true },
        .{ .offset = 24, .name = "leaf", .addend = 0, .function = false },
        .{ .offset = 32, .name = "roc__d0", .addend = 0, .function = false },
    };
    var prepared = try PreparedData.init(allocator, &.{}, &.{}, .copy, &.{
        .{ .name = "roc__d0", .bytes = "0123456701234567012345670123456701234567", .alignment = 8, .symbol_offset = 0, .relocations = &relocations, .program_local_name = true },
        .{ .name = "leaf", .bytes = "leaf value", .alignment = 1, .symbol_offset = 0 },
        .{ .name = "unreferenced", .bytes = "not reached", .alignment = 1, .symbol_offset = 0 },
    });
    var prepared_live = true;
    defer if (prepared_live) prepared.deinit();
    const targets = prepared.items.get("roc__d0").?.targets;
    try std.testing.expectEqual(@as(usize, 2), targets.data.len);
    try std.testing.expectEqual(@as(usize, 4), targets.all.len);
    var arena = collections.SingleThreadArena.init(allocator);
    var arena_owned = true;
    defer if (arena_owned) arena.deinit();
    const a = arena.allocator();
    const refs = [_]NamedRelocation{.{ .offset = 0, .name = "roc__d0", .scope = .program, .kind = .{ .data = .rel32 } }};
    const first = try captureData(allocator, a, &refs, &prepared);
    const second = try captureData(allocator, a, &refs, &prepared);
    try std.testing.expectEqual(@as(usize, 2), first.len);
    try std.testing.expectEqual(first[0].bytes.ptr, second[0].bytes.ptr);
    try std.testing.expectEqual(first[0].relocations.ptr, second[0].relocations.ptr);
    const excerpts = try a.alloc(Excerpt, 2);
    for (excerpts, [_][]const DataItem{ first, second }, 0..) |*excerpt, data, i| excerpt.* = .{
        .kind = .{ .proc = lir.ProcIdentity.forTest(@intCast(i + 1)) },
        .code = "code",
        .entry = 0,
        .frame = null,
        .refs = &.{},
        .relocations = &refs,
        .data = data,
    };
    const owners = try Set.retainOwners(a, excerpts);
    var source = Set{ .arena = arena, .excerpts = excerpts, .owners = owners };
    arena_owned = false;
    var source_live = true;
    defer if (source_live) source.deinit();
    var aliases = std.StringHashMap([]const u8).init(allocator);
    defer aliases.deinit();
    var reachable = try retainReachable(allocator, &source, &prepared, .{
        .procs = &.{lir.ProcIdentity.forTest(1)},
        .data = &.{},
        .helper_aliases = &aliases,
    });
    defer reachable.deinit();
    try std.testing.expectEqual(@as(usize, 1), reachable.excerpts.len);
    try std.testing.expectEqual(first[0].bytes.ptr, reachable.excerpts[0].data[0].bytes.ptr);
    prepared.deinit();
    prepared_live = false;
    var copied = try copySet(allocator, &source);
    defer copied.deinit();
    try std.testing.expectEqual(source.excerpts[0].data[0].bytes.ptr, copied.excerpts[0].data[0].bytes.ptr);
    var renamed = try combineDistinct(allocator, &.{&source});
    defer renamed.deinit();
    try std.testing.expectEqualStrings("roc__d0", source.excerpts[0].data[0].name);
    try std.testing.expectEqualStrings("roc__d0", source.excerpts[0].data[0].relocations[4].name);
    try std.testing.expect(std.mem.startsWith(u8, renamed.excerpts[0].data[0].name, content_data_prefix));
    // Renaming gives the items new metadata over the same payload bytes.
    try std.testing.expectEqual(source.excerpts[0].data[0].bytes.ptr, renamed.excerpts[0].data[0].bytes.ptr);
    source.deinit();
    source_live = false;
    try std.testing.expectEqualStrings("0123456701234567012345670123456701234567", renamed.excerpts[0].data[0].bytes);
    try std.testing.expectEqualStrings("leaf value", reachable.excerpts[0].data[1].bytes);
    var arranged = try arrange(allocator, &reachable, &.{});
    defer arranged.deinit();
    try std.testing.expectEqualStrings("leaf value", copied.excerpts[0].data[1].bytes);
    try std.testing.expectEqualStrings("roc__d0", copied.excerpts[0].data[0].relocations[4].name);
}

test "shared constant graphs visit each node once and survive independent owners" {
    var deterministic = collections.DeterministicAllocator.init(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(deterministic.allocator(), testSharedGraphs, .{});
}

fn testSharedGraphs(allocator: Allocator) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const refs = [_]NamedRelocation{.{ .offset = 0, .name = "roc__d0", .scope = .program, .kind = .{ .data = .rel32 } }};
    const edges = [_]DataRelocation{
        .{ .offset = 0, .name = "roc__d1", .addend = 0, .function = false },
        .{ .offset = 8, .name = "roc__d0", .addend = 0, .function = false },
    };
    var catalog = try PreparedData.init(allocator, &.{}, &.{}, .copy, &.{
        testItem("roc__d0", &@as([16]u8, @splat(0)), &edges, true),
        testItem("roc__d1", "leaf", &.{}, true),
        testItem("roc__d2", "unreachable", &.{}, true),
    });
    var catalog_live = true;
    defer if (catalog_live) catalog.deinit();
    var arena = collections.SingleThreadArena.init(allocator);
    var arena_live = true;
    defer if (arena_live) arena.deinit();
    const a = arena.allocator();
    const excerpts = try a.alloc(Excerpt, 2);
    for (excerpts, 0..) |*excerpt, index| {
        excerpt.* = testProc(@intCast(index + 1), "code", &.{}, &.{}, &refs, &.{});
        excerpt.data_graph = try captureGraph(a, &refs, &catalog);
    }
    const owners = try Set.retainOwners(a, excerpts);
    var source = Set{ .arena = arena, .excerpts = excerpts, .owners = owners };
    arena_live = false;
    defer source.deinit();
    try std.testing.expectEqual(@as(usize, 1), owners.len);
    var copy = try copySet(allocator, &source);
    defer copy.deinit();
    catalog.deinit();
    catalog_live = false;
    var collector = DataCollector{ .allocator = allocator };
    defer collector.deinit();
    for (copy.excerpts) |excerpt| try collector.add(excerpt);
    try std.testing.expectEqual(@as(usize, 2), collector.items.items.len);
    try std.testing.expectEqualStrings("leaf", collector.items.items[1].bytes);
    try std.testing.expectEqual(source.excerpts[0].data_graph.?.graph, copy.excerpts[1].data_graph.?.graph);
    var arranged = try arrange(allocator, &copy, &.{});
    defer arranged.deinit();
    try std.testing.expectEqual(@as(usize, 2), arranged.data.len);
    try std.testing.expectEqual(@as(usize, 0), arranged.set.excerpts[0].data.len);
    try std.testing.expect(arranged.set.excerpts[0].data_graph != null);
    var combined = try combineDistinct(allocator, &.{&copy});
    defer combined.deinit();
    try std.testing.expect(combined.excerpts[0].data_graph != null);
    try std.testing.expectEqual(combined.excerpts[0].data_graph.?.graph, combined.excerpts[1].data_graph.?.graph);
}

test "shared graphs publish transitive code pointer eligibility through cycles" {
    const allocator = std.testing.allocator;
    const root_edges = [_]DataRelocation{.{ .offset = 0, .name = "leaf", .addend = 0, .function = false }};
    const leaf_edges = [_]DataRelocation{
        .{ .offset = 0, .name = "root", .addend = 0, .function = false },
        .{ .offset = 8, .name = "code", .addend = 0, .function = true },
    };
    var prepared = try PreparedData.init(allocator, &.{}, &.{}, .copy, &.{
        testItem("root", "00000000", &root_edges, false),
        testItem("leaf", "0000000000000000", &leaf_edges, false),
        testItem("plain", "plain", &.{}, false),
    });
    defer prepared.deinit();
    var arena = collections.SingleThreadArena.init(allocator);
    defer arena.deinit();
    const refs = [_]NamedRelocation{.{ .offset = 0, .name = "root", .scope = .program, .kind = .{ .data = .rel32 } }};
    var excerpt = testProc(1, "code", &.{}, &.{}, &refs, &.{});
    excerpt.data_graph = try captureGraph(arena.allocator(), &refs, &prepared);
    try std.testing.expect(namesProgramLocalSymbols(excerpt));
    const plain_refs = [_]NamedRelocation{.{ .offset = 0, .name = "plain", .scope = .program, .kind = .{ .data = .rel32 } }};
    excerpt.relocations = &plain_refs;
    excerpt.data_graph = try captureGraph(arena.allocator(), &plain_refs, &prepared);
    try std.testing.expect(!namesProgramLocalSymbols(excerpt));
    excerpt.data_graph = null;
    try std.testing.expect(namesProgramLocalSymbols(excerpt));
}

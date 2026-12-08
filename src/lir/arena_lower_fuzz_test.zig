//! Differential, real-ARC, real-ScopedArena, and adversarial certifier tests for `ArenaLower`.
//!
//! Verifies Stage 1B.1 end-to-end:
//! 1. Flagship `binary_trees` benchmark (`make_tree` + `check_tree` + `long_lived` + inner-loop
//!    `temp_tree`) run through real `Arc.insert` (and Debug `ArcCertify`) -> `ArenaLower.run`
//!    -> `ArenaLower.verifyLowered` -> bit-exact differential execution on a real
//!    `builtins.scoped_arena.ScopedArena`-backed leak-checking VM proving:
//!    - bit-exact checksum match,
//!    - `make_tree__arena` specialized with `ProcArenaInfo.takes_caller_arena = true`,
//!    - 0 heap allocations for all temporary and `long_lived` trees,
//!    - 0 executed RC statements across all promoted trees,
//!    - 0 leaked heap objects and 0 leaked `ScopedArena` slab bytes,
//!    - O(1) peak slab bytes across 4x..40x loop iterations.
//! 2. 300-seed compositional typed LIR differential fuzzer randomly composing boxes, nested
//!    tags, lists, borrows, branches, early returns, nested loops, helper callees, and mixed
//!    heap/arena paths through real `Arc.insert` + `ArenaLower.run` + `ArenaLower.verifyLowered`
//!    + bit-exact differential execution with use-after-free, use-after-reset, stack-slot
//!    overwrite, RC-on-promoted-pointer, and zero-leak detection.
//! 3. Exhaustive adversarial negative tests verifying `ArenaLower.verifyLowered` rejects
//!    every violation of S1/S2/S3/S4, LIFO mark-stack discipline, and `pass_arena` ABI matching.

const std = @import("std");
const testing = std.testing;
const base = @import("base");
const builtins = @import("builtins");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const Arc = @import("arc.zig");
const ArenaLower = @import("arena_lower.zig");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;
const CFStmtId = LIR.CFStmtId;
const JoinPointId = LIR.JoinPointId;
const LocalId = LIR.LocalId;
const LirProcSpecId = LIR.LirProcSpecId;
const GuardedList = LirStore.GuardedList;
const ScopedArena = builtins.scoped_arena.ScopedArena;
const Mark = builtins.scoped_arena.Mark;
const RocOps = builtins.host_abi.RocOps;

// Real leak-tracking RocOps host driving `builtins.scoped_arena.ScopedArena`

const SlabRecord = struct {
    len: usize,
    alignment: usize,
};

const TrackingHost = struct {
    allocator: Allocator,
    live_slabs: std.AutoHashMapUnmanaged(usize, SlabRecord) = .empty,
    live_bytes: usize = 0,
    peak_bytes: usize = 0,
    total_allocs: usize = 0,
    total_deallocs: usize = 0,
    ops: RocOps = undefined,

    fn init(allocator: Allocator) TrackingHost {
        return .{ .allocator = allocator };
    }

    fn deinit(self: *TrackingHost) void {
        self.live_slabs.deinit(self.allocator);
    }

    fn rocOps(self: *TrackingHost) *RocOps {
        self.ops = .{
            .env = @ptrCast(self),
            .roc_alloc = rocAlloc,
            .roc_dealloc = rocDealloc,
            .roc_realloc = rocRealloc,
            .roc_dbg = rocNoop,
            .roc_expect_failed = rocNoop,
            .roc_crashed = rocCrash,
            .hosted_fns = builtins.host_abi.emptyHostedFunctions(),
        };
        return &self.ops;
    }

    fn rocAlloc(ops: *RocOps, length: usize, alignment: usize) callconv(.c) *anyopaque {
        const self: *TrackingHost = @ptrCast(@alignCast(ops.env));
        const align_val = std.mem.Alignment.fromByteUnits(@max(alignment, 1));
        const raw = self.allocator.rawAlloc(length, align_val, @returnAddress()) orelse @panic("OOM in TrackingHost.rocAlloc");
        const addr = @intFromPtr(raw);
        self.live_slabs.put(self.allocator, addr, .{ .len = length, .alignment = @max(alignment, 1) }) catch @panic("OOM in TrackingHost map");
        self.live_bytes += length;
        if (self.live_bytes > self.peak_bytes) self.peak_bytes = self.live_bytes;
        self.total_allocs += 1;
        return @ptrCast(raw);
    }

    fn rocDealloc(ops: *RocOps, ptr: *anyopaque, alignment: usize) callconv(.c) void {
        const self: *TrackingHost = @ptrCast(@alignCast(ops.env));
        const addr = @intFromPtr(ptr);
        const rec = self.live_slabs.fetchRemove(addr) orelse @panic("double free or unknown pointer in TrackingHost.rocDealloc");
        std.debug.assert(rec.value.alignment == @max(alignment, 1));
        self.live_bytes -= rec.value.len;
        self.total_deallocs += 1;
        const align_val = std.mem.Alignment.fromByteUnits(rec.value.alignment);
        const slice: []u8 = @as([*]u8, @ptrCast(ptr))[0..rec.value.len];
        self.allocator.rawFree(slice, align_val, @returnAddress());
    }

    fn rocRealloc(_: *RocOps, _: *anyopaque, _: usize, _: usize) callconv(.c) *anyopaque {
        @panic("ScopedArena must never call roc_realloc");
    }

    fn rocNoop(_: *RocOps, _: [*]const u8, _: usize) callconv(.c) void {}

    fn rocCrash(_: *RocOps, _: [*]const u8, _: usize) callconv(.c) void {
        @panic("unexpected ScopedArena crash");
    }
};

// Real-ScopedArena + Heap-RC + Stack-Slot Reference LIR Interpreter

const VmError = Allocator.Error || error{
    RcOnPromotedPointer,
    UseAfterHeapFree,
    UseAfterArenaReset,
    UseAfterStackReturn,
    UseAfterStackSlotOverwrite,
    UnbalancedArenaMark,
    ArenaAllocWithoutActiveArena,
    PassArenaAbiViolation,
    UninitializedRead,
    HeapLeakDetected,
    ArenaSlabLeakDetected,
    StepLimitExceeded,
    UnsupportedStmt,
    UnsupportedLowLevel,
    OutOfBoundsListAccess,
    Crashed,
};

const StorageTag = enum {
    heap,
    arena,
    stack,
};

const PtrRef = struct {
    storage: StorageTag,
    /// For `.heap`: index into `vm.heap_objs`.
    /// For `.arena`: index into `vm.arena_objs`.
    /// For `.stack`: index into `vm.stack_objs`.
    id: u32,
    /// Generation stamped at creation; compared against the owning slot/arena/frame.
    gen: u32,
    /// By-value `RocList.length` header word, read directly by `list_len`
    /// without dereferencing the backing allocation (`LowLevel.representationArgs()`).
    list_len: u64 = 0,
};

const Val = union(enum) {
    uninit,
    u64_val: u64,
    ptr: PtrRef,
    struct_val: []Val,
    tag_val: struct {
        disc: u32,
        payload: ?*Val,
    },
};

const ObjPayload = union(enum) {
    box: Val,
    list: []Val,
};

const HeapObj = struct {
    rc: u32,
    alive: bool,
    gen: u32,
    payload: ObjPayload,
};

const ArenaObj = struct {
    arena_id: u32,
    scope_depth: u16,
    alive: bool,
    gen: u32,
    /// Backing bytes allocated directly inside the real `ScopedArena`.
    backing: [*]u8,
    backing_len: usize,
    payload: ObjPayload,
};

const StackObj = struct {
    frame_id: u32,
    stmt_id: CFStmtId,
    alive: bool,
    gen: u32,
    payload: ObjPayload,
};

const ActiveArena = struct {
    id: u32,
    arena: ScopedArena,
    /// Stack of `(slot, depth, saved_mark)` owned by this arena.
    marks: std.ArrayList(struct {
        slot: u16,
        depth: u16,
        saved: Mark,
    }) = .empty,
};

const VmStats = struct {
    result: u64 = 0,
    heap_allocs: usize = 0,
    arena_allocs: usize = 0,
    stack_allocs: usize = 0,
    rc_ops: usize = 0,
    live_heap_objs: usize = 0,
    live_slab_bytes: usize = 0,
    peak_slab_bytes: usize = 0,
};

const ArenaLirVm = struct {
    allocator: Allocator,
    val_arena: std.heap.ArenaAllocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    host: TrackingHost,
    heap_objs: std.ArrayList(HeapObj) = .empty,
    arena_objs: std.ArrayList(ArenaObj) = .empty,
    stack_objs: std.ArrayList(StackObj) = .empty,
    next_gen: u32 = 1,
    next_arena_id: u32 = 1,
    next_frame_id: u32 = 1,
    steps: usize = 0,
    heap_allocs: usize = 0,
    arena_allocs: usize = 0,
    stack_allocs: usize = 0,
    rc_ops: usize = 0,

    fn init(allocator: Allocator, store: *const LirStore, layouts: *const layout_mod.Store) ArenaLirVm {
        return .{
            .allocator = allocator,
            .val_arena = std.heap.ArenaAllocator.init(allocator),
            .store = store,
            .layouts = layouts,
            .host = TrackingHost.init(allocator),
        };
    }

    fn deinit(self: *ArenaLirVm) void {
        self.heap_objs.deinit(self.allocator);
        self.arena_objs.deinit(self.allocator);
        self.stack_objs.deinit(self.allocator);
        self.val_arena.deinit();
        self.host.deinit();
    }

    fn cloneVal(self: *ArenaLirVm, v: Val) Allocator.Error!Val {
        const va = self.val_arena.allocator();
        return switch (v) {
            .uninit => .uninit,
            .u64_val => |x| .{ .u64_val = x },
            .ptr => |p| .{ .ptr = p },
            .struct_val => |fields| blk: {
                const copy = try va.alloc(Val, fields.len);
                for (fields, 0..) |f, i| copy[i] = try self.cloneVal(f);
                break :blk .{ .struct_val = copy };
            },
            .tag_val => |tv| blk: {
                const p_copy: ?*Val = if (tv.payload) |p| pblk: {
                    const slot = try va.create(Val);
                    slot.* = try self.cloneVal(p.*);
                    break :pblk slot;
                } else null;
                break :blk .{ .tag_val = .{ .disc = tv.disc, .payload = p_copy } };
            },
        };
    }

    fn derefObj(self: *ArenaLirVm, ref: PtrRef) VmError!*ObjPayload {
        switch (ref.storage) {
            .heap => {
                const obj = &self.heap_objs.items[ref.id];
                if (!obj.alive or obj.gen != ref.gen or obj.rc == 0) return error.UseAfterHeapFree;
                return &obj.payload;
            },
            .arena => {
                const obj = &self.arena_objs.items[ref.id];
                if (!obj.alive or obj.gen != ref.gen) return error.UseAfterArenaReset;
                // Confirm real ScopedArena sentinel bytes are still intact (not poisoned by reset).
                if (obj.backing_len >= 8) {
                    const tag = std.mem.readInt(u64, obj.backing[0..8], .little);
                    if (tag != (@as(u64, obj.gen) ^ 0xA5A5_5A5A_1234_5678)) return error.UseAfterArenaReset;
                }
                return &obj.payload;
            },
            .stack => {
                const obj = &self.stack_objs.items[ref.id];
                if (!obj.alive) return error.UseAfterStackReturn;
                if (obj.gen != ref.gen) return error.UseAfterStackSlotOverwrite;
                return &obj.payload;
            },
        }
    }

    fn allocObj(
        self: *ArenaLirVm,
        storage: LIR.AllocStorage,
        frame_id: u32,
        stmt_id: CFStmtId,
        active_arena: ?*ActiveArena,
        payload: ObjPayload,
    ) VmError!PtrRef {
        const gen = self.next_gen;
        self.next_gen += 1;
        const header_list_len: u64 = switch (payload) {
            .box => 0,
            .list => |elems| elems.len,
        };
        switch (storage) {
            .heap => {
                const id: u32 = @intCast(self.heap_objs.items.len);
                try self.heap_objs.append(self.allocator, .{
                    .rc = 1,
                    .alive = true,
                    .gen = gen,
                    .payload = payload,
                });
                self.heap_allocs += 1;
                return .{ .storage = .heap, .id = id, .gen = gen, .list_len = header_list_len };
            },
            .scoped_arena => {
                const aa = active_arena orelse return error.ArenaAllocWithoutActiveArena;
                const byte_len: usize = switch (payload) {
                    .box => 32,
                    .list => |elems| 16 + elems.len * 8,
                };
                const mem = aa.arena.alloc(byte_len, 8, self.host.rocOps());
                std.mem.writeInt(u64, mem[0..8], @as(u64, gen) ^ 0xA5A5_5A5A_1234_5678, .little);
                const id: u32 = @intCast(self.arena_objs.items.len);
                const cur_depth: u16 = if (aa.marks.items.len > 0) @intCast(aa.marks.items.len - 1) else 0;
                try self.arena_objs.append(self.allocator, .{
                    .arena_id = aa.id,
                    .scope_depth = cur_depth,
                    .alive = true,
                    .gen = gen,
                    .backing = mem,
                    .backing_len = byte_len,
                    .payload = payload,
                });
                self.arena_allocs += 1;
                return .{ .storage = .arena, .id = id, .gen = gen, .list_len = header_list_len };
            },
            .stack_frame => {
                // Single stack slot per (frame_id, stmt_id): re-executing the same
                // `.stack_frame` alloc in a loop overwrites and invalidates the previous slot!
                for (self.stack_objs.items, 0..) |*so, idx| {
                    if (so.frame_id == frame_id and so.stmt_id == stmt_id) {
                        so.gen = gen;
                        so.alive = true;
                        so.payload = payload;
                        self.stack_allocs += 1;
                        return .{ .storage = .stack, .id = @intCast(idx), .gen = gen, .list_len = header_list_len };
                    }
                }
                const id: u32 = @intCast(self.stack_objs.items.len);
                try self.stack_objs.append(self.allocator, .{
                    .frame_id = frame_id,
                    .stmt_id = stmt_id,
                    .alive = true,
                    .gen = gen,
                    .payload = payload,
                });
                self.stack_allocs += 1;
                return .{ .storage = .stack, .id = id, .gen = gen, .list_len = header_list_len };
            },
        }
    }

    fn poisonArenaDepth(self: *ArenaLirVm, arena_id: u32, min_depth: u16) void {
        for (self.arena_objs.items) |*ao| {
            if (ao.arena_id == arena_id and ao.alive and ao.scope_depth >= min_depth) {
                ao.alive = false;
                @memset(ao.backing[0..ao.backing_len], 0xDD);
            }
        }
    }

    fn poisonFrameStack(self: *ArenaLirVm, frame_id: u32) void {
        for (self.stack_objs.items) |*so| {
            if (so.frame_id == frame_id) so.alive = false;
        }
    }

    fn applyIncref(self: *ArenaLirVm, v: Val, delta: u32) VmError!void {
        switch (v) {
            .uninit, .u64_val => {},
            .ptr => |p| {
                if (p.storage != .heap) return error.RcOnPromotedPointer;
                const obj = &self.heap_objs.items[p.id];
                if (!obj.alive or obj.gen != p.gen or obj.rc == 0) return error.UseAfterHeapFree;
                obj.rc += delta;
            },
            .struct_val => |fields| {
                for (fields) |f| try self.applyIncref(f, delta);
            },
            .tag_val => |tv| {
                if (tv.payload) |p| try self.applyIncref(p.*, delta);
            },
        }
    }

    fn applyDecref(self: *ArenaLirVm, v: Val) VmError!void {
        switch (v) {
            .uninit, .u64_val => {},
            .ptr => |p| {
                if (p.storage != .heap) return error.RcOnPromotedPointer;
                const obj = &self.heap_objs.items[p.id];
                if (!obj.alive or obj.gen != p.gen or obj.rc == 0) return error.UseAfterHeapFree;
                obj.rc -= 1;
                if (obj.rc == 0) {
                    obj.alive = false;
                    switch (obj.payload) {
                        .box => |inner| try self.applyDecref(inner),
                        .list => |elems| {
                            for (elems) |el| try self.applyDecref(el);
                        },
                    }
                }
            },
            .struct_val => |fields| {
                for (fields) |f| try self.applyDecref(f);
            },
            .tag_val => |tv| {
                if (tv.payload) |p| try self.applyDecref(p.*);
            },
        }
    }

    fn applyFree(self: *ArenaLirVm, v: Val) VmError!void {
        switch (v) {
            .uninit, .u64_val => {},
            .ptr => |p| {
                if (p.storage != .heap) return error.RcOnPromotedPointer;
                const obj = &self.heap_objs.items[p.id];
                if (!obj.alive or obj.gen != p.gen) return error.UseAfterHeapFree;
                obj.rc = 0;
                obj.alive = false;
            },
            .struct_val => |fields| {
                for (fields) |f| try self.applyFree(f);
            },
            .tag_val => |tv| {
                if (tv.payload) |p| try self.applyFree(p.*);
            },
        }
    }

    fn evalProc(
        self: *ArenaLirVm,
        proc_id: LirProcSpecId,
        arg_vals: []const Val,
        caller_arena: ?*ActiveArena,
    ) VmError!Val {
        const spec = self.store.getProcSpec(proc_id);
        const info = self.store.procArenaInfo(proc_id);
        if (info.takes_caller_arena != (caller_arena != null)) return error.PassArenaAbiViolation;

        const frame_id = self.next_frame_id;
        self.next_frame_id += 1;
        defer self.poisonFrameStack(frame_id);

        // Local arena owned by this procedure when `!takes_caller_arena`.
        var owned_arena: ActiveArena = .{
            .id = self.next_arena_id,
            .arena = ScopedArena.init(),
        };
        if (!info.takes_caller_arena) self.next_arena_id += 1;
        defer owned_arena.marks.deinit(self.allocator);
        // Safety cleanup if an error is returned early (note: on normal return we assert
        // `arena_exit(.deinit)` already released all slabs so `owned_arena.arena` is empty!).
        errdefer owned_arena.arena.deinit(self.host.rocOps());

        // For `takes_caller_arena`, loop marks push/pop onto `caller_arena`'s real ScopedArena,
        // tracked via `frame_mark_base` so we verify this frame pops every mark it pushed.
        const active_arena: *ActiveArena = if (info.takes_caller_arena) caller_arena.? else &owned_arena;
        const frame_mark_base = active_arena.marks.items.len;

        const body = spec.body.get() orelse return error.UnsupportedStmt;

        // Collect all join bodies in this proc.
        var join_bodies = collections.DenseMap(JoinPointId, CFStmtId).init(self.allocator);
        defer join_bodies.deinit();
        {
            var seen = collections.DenseMap(CFStmtId, void).init(self.allocator);
            defer seen.deinit();
            var stack = std.ArrayList(CFStmtId).empty;
            defer stack.deinit(self.allocator);
            try seen.put(body, {});
            try stack.append(self.allocator, body);
            const Ctx = struct {
                seen: *collections.DenseMap(CFStmtId, void),
                stack: *std.ArrayList(CFStmtId),
                allocator: Allocator,
                err: ?Allocator.Error = null,
                fn v(c: *@This(), succ: CFStmtId) void {
                    if (c.err != null) return;
                    const gop = c.seen.getOrPut(succ) catch |e| {
                        c.err = e;
                        return;
                    };
                    if (!gop.found_existing) {
                        c.stack.append(c.allocator, succ) catch |e| {
                            c.err = e;
                        };
                    }
                }
            };
            while (stack.pop()) |sid| {
                const sp = self.store.getCFStmtImmediate(sid);
                if (sp.* == .join) try join_bodies.put(sp.join.id, sp.join.body);
                var c: Ctx = .{ .seen = &seen, .stack = &stack, .allocator = self.allocator };
                @import("body_clone.zig").forEachSuccessor(self.store, sp, .{ .switch_edges = .arms_only, .join_body = true }, &c, Ctx.v);
                if (c.err) |e| return e;
            }
        }

        var locals = collections.DenseMap(LocalId, Val).init(self.allocator);
        defer locals.deinit();

        const proc_args = self.store.getLocalSpan(spec.args);
        std.debug.assert(proc_args.len == arg_vals.len);
        for (0..proc_args.len) |i| {
            try locals.put(GuardedList.at(proc_args, i), arg_vals[i]);
        }

        var cur = body;
        while (true) {
            self.steps += 1;
            if (self.steps > 2_000_000) return error.StepLimitExceeded;
            const stmt = self.store.getCFStmt(cur);

            switch (stmt) {
                .init_uninitialized => |s| {
                    try locals.put(s.target, .uninit);
                    cur = s.next;
                },
                .assign_literal => |s| {
                    const val: Val = switch (s.value) {
                        .i64_literal => |lit| .{ .u64_val = @bitCast(lit.value) },
                        .i128_literal, .f64_literal, .f32_literal, .dec_literal, .str_literal, .bytes_literal, .static_data, .proc_ref => return error.UnsupportedStmt,
                    };
                    try locals.put(s.target, val);
                    cur = s.next;
                },
                .assign_ref => |s| {
                    const src = locals.get(s.op.source) orelse return error.UninitializedRead;
                    const dst_val: Val = switch (s.op.kind) {
                        .local, .nominal => try self.cloneVal(src),
                        .field => switch (src) {
                            .struct_val => |flds| try self.cloneVal(flds[s.op.index]),
                            .uninit, .u64_val, .ptr, .tag_val => return error.UnsupportedStmt,
                        },
                        .discriminant => switch (src) {
                            .tag_val => |tv| .{ .u64_val = tv.disc },
                            .uninit, .u64_val, .ptr, .struct_val => return error.UnsupportedStmt,
                        },
                        .tag_payload => switch (src) {
                            .tag_val => |tv| try self.cloneVal(tv.payload.?.*),
                            .uninit, .u64_val, .ptr, .struct_val => return error.UnsupportedStmt,
                        },
                        .tag_payload_struct, .list_reinterpret => return error.UnsupportedStmt,
                    };
                    try locals.put(s.target, dst_val);
                    cur = s.next;
                },
                .set_local => |s| {
                    const v = locals.get(s.value) orelse return error.UninitializedRead;
                    try locals.put(s.target, try self.cloneVal(v));
                    cur = s.next;
                },
                .assign_struct => |s| {
                    const va = self.val_arena.allocator();
                    const flds = self.store.getLocalSpan(s.fields);
                    const arr = try va.alloc(Val, flds.len);
                    for (0..flds.len) |i| {
                        const fv = locals.get(GuardedList.at(flds, i)) orelse return error.UninitializedRead;
                        arr[i] = try self.cloneVal(fv);
                    }
                    try locals.put(s.target, .{ .struct_val = arr });
                    cur = s.next;
                },
                .assign_tag => |s| {
                    const va = self.val_arena.allocator();
                    const p: ?*Val = if (s.payload) |pid| blk: {
                        const pv = locals.get(pid) orelse return error.UninitializedRead;
                        const slot = try va.create(Val);
                        slot.* = try self.cloneVal(pv);
                        break :blk slot;
                    } else null;
                    try locals.put(s.target, .{ .tag_val = .{ .disc = s.discriminant, .payload = p } });
                    cur = s.next;
                },
                .assign_list => |s| {
                    const va = self.val_arena.allocator();
                    const elems = self.store.getLocalSpan(s.elems);
                    const arr = try va.alloc(Val, elems.len);
                    for (0..elems.len) |i| {
                        const ev = locals.get(GuardedList.at(elems, i)) orelse return error.UninitializedRead;
                        arr[i] = try self.cloneVal(ev);
                    }
                    const aa_opt: ?*ActiveArena = if (s.storage == .scoped_arena) blk: {
                        if (!info.takes_caller_arena and active_arena.marks.items.len == frame_mark_base) {
                            return error.ArenaAllocWithoutActiveArena;
                        }
                        break :blk active_arena;
                    } else null;
                    const ref = try self.allocObj(s.storage, frame_id, cur, aa_opt, .{ .list = arr });
                    try locals.put(s.target, .{ .ptr = ref });
                    cur = s.next;
                },
                .assign_low_level => |s| {
                    const args = self.store.getLocalSpan(s.args);
                    const storage = self.store.stmtRowOrDefault(s.extra).alloc_storage;
                    const aa_opt: ?*ActiveArena = if (storage == .scoped_arena) blk: {
                        if (!info.takes_caller_arena and active_arena.marks.items.len == frame_mark_base) {
                            return error.ArenaAllocWithoutActiveArena;
                        }
                        break :blk active_arena;
                    } else null;
                    if (s.op == .box_box) {
                        const pv = locals.get(GuardedList.at(args, 0)) orelse return error.UninitializedRead;
                        const ref = try self.allocObj(storage, frame_id, cur, aa_opt, .{ .box = try self.cloneVal(pv) });
                        try locals.put(s.target, .{ .ptr = ref });
                    } else if (s.op == .box_alloc_zeroed) {
                        const ref = try self.allocObj(storage, frame_id, cur, aa_opt, .{ .box = .{ .u64_val = 0 } });
                        try locals.put(s.target, .{ .ptr = ref });
                    } else if (s.op == .box_unbox_borrowed) {
                        const bv = locals.get(GuardedList.at(args, 0)) orelse return error.UninitializedRead;
                        const payload = try self.derefObj(bv.ptr);
                        try locals.put(s.target, try self.cloneVal(payload.box));
                    } else if (s.op == .list_with_capacity) {
                        const va = self.val_arena.allocator();
                        const arr = try va.alloc(Val, 0);
                        const ref = try self.allocObj(storage, frame_id, cur, aa_opt, .{ .list = arr });
                        try locals.put(s.target, .{ .ptr = ref });
                    } else if (s.op == .list_len) {
                        const lv = locals.get(GuardedList.at(args, 0)) orelse return error.UninitializedRead;
                        // `list_len` is a `representationArg` in `base.LowLevel`: it reads the
                        // inline header length word without dereferencing the backing allocation.
                        try locals.put(s.target, .{ .u64_val = lv.ptr.list_len });
                    } else if (s.op == .list_get_unsafe) {
                        const lv = locals.get(GuardedList.at(args, 0)) orelse return error.UninitializedRead;
                        const iv = locals.get(GuardedList.at(args, 1)) orelse return error.UninitializedRead;
                        const payload = try self.derefObj(lv.ptr);
                        const idx: usize = @intCast(iv.u64_val);
                        if (idx >= payload.list.len) return error.OutOfBoundsListAccess;
                        try locals.put(s.target, try self.cloneVal(payload.list[idx]));
                    } else if (s.op == .num_int_add_wrap) {
                        const a = (locals.get(GuardedList.at(args, 0)) orelse return error.UninitializedRead).u64_val;
                        const b = (locals.get(GuardedList.at(args, 1)) orelse return error.UninitializedRead).u64_val;
                        try locals.put(s.target, .{ .u64_val = a +% b });
                    } else if (s.op == .num_int_sub_wrap) {
                        const a = (locals.get(GuardedList.at(args, 0)) orelse return error.UninitializedRead).u64_val;
                        const b = (locals.get(GuardedList.at(args, 1)) orelse return error.UninitializedRead).u64_val;
                        try locals.put(s.target, .{ .u64_val = a -% b });
                    } else if (s.op == .num_int_mul_wrap) {
                        const a = (locals.get(GuardedList.at(args, 0)) orelse return error.UninitializedRead).u64_val;
                        const b = (locals.get(GuardedList.at(args, 1)) orelse return error.UninitializedRead).u64_val;
                        try locals.put(s.target, .{ .u64_val = a *% b });
                    } else if (s.op == .num_is_lt) {
                        const a = (locals.get(GuardedList.at(args, 0)) orelse return error.UninitializedRead).u64_val;
                        const b = (locals.get(GuardedList.at(args, 1)) orelse return error.UninitializedRead).u64_val;
                        try locals.put(s.target, .{ .u64_val = @intFromBool(a < b) });
                    } else if (s.op == .num_is_eq) {
                        const a = (locals.get(GuardedList.at(args, 0)) orelse return error.UninitializedRead).u64_val;
                        const b = (locals.get(GuardedList.at(args, 1)) orelse return error.UninitializedRead).u64_val;
                        try locals.put(s.target, .{ .u64_val = @intFromBool(a == b) });
                    } else if (s.op == .num_bitwise_xor) {
                        const a = (locals.get(GuardedList.at(args, 0)) orelse return error.UninitializedRead).u64_val;
                        const b = (locals.get(GuardedList.at(args, 1)) orelse return error.UninitializedRead).u64_val;
                        try locals.put(s.target, .{ .u64_val = a ^ b });
                    } else {
                        return error.UnsupportedLowLevel;
                    }
                    cur = s.next;
                },
                .assign_call => |s| {
                    const extra = self.store.stmtRowOrDefault(s.extra);
                    const args = self.store.getLocalSpan(s.args);
                    const cargs = try self.allocator.alloc(Val, args.len);
                    defer self.allocator.free(cargs);
                    for (0..args.len) |i| {
                        cargs[i] = try self.cloneVal(locals.get(GuardedList.at(args, i)) orelse return error.UninitializedRead);
                    }
                    const pass_aa: ?*ActiveArena = if (extra.pass_arena) blk: {
                        if (!info.takes_caller_arena and active_arena.marks.items.len == frame_mark_base) {
                            return error.ArenaAllocWithoutActiveArena;
                        }
                        break :blk active_arena;
                    } else null;
                    const res = try self.evalProc(s.proc, cargs, pass_aa);
                    try locals.put(s.target, res);
                    cur = s.next;
                },
                .incref => |s| {
                    self.rc_ops += 1;
                    const v = locals.get(s.value) orelse return error.UninitializedRead;
                    try self.applyIncref(v, s.count);
                    cur = s.next;
                },
                .decref => |s| {
                    self.rc_ops += 1;
                    const v = locals.get(s.value) orelse return error.UninitializedRead;
                    try self.applyDecref(v);
                    cur = s.next;
                },
                .decref_if_initialized => |s| {
                    self.rc_ops += 1;
                    const dec = self.store.stmtRow(s.data);
                    const cv = (locals.get(s.cond) orelse return error.UninitializedRead).u64_val;
                    if ((cv & dec.cond_mask) == dec.cond_mask) {
                        const v = locals.get(s.value) orelse return error.UninitializedRead;
                        try self.applyDecref(v);
                    }
                    cur = s.next;
                },
                .free => |s| {
                    self.rc_ops += 1;
                    const v = locals.get(s.value) orelse return error.UninitializedRead;
                    try self.applyFree(v);
                    cur = s.next;
                },
                .arena_enter => |ae| {
                    const local_depth = active_arena.marks.items.len - frame_mark_base;
                    if (ae.depth != local_depth) return error.UnbalancedArenaMark;
                    const saved = active_arena.arena.mark();
                    try active_arena.marks.append(self.allocator, .{
                        .slot = ae.mark_slot,
                        .depth = ae.depth,
                        .saved = saved,
                    });
                    cur = ae.next;
                },
                .arena_exit => |ax| {
                    if (active_arena.marks.items.len <= frame_mark_base) return error.UnbalancedArenaMark;
                    const top = active_arena.marks.items[active_arena.marks.items.len - 1];
                    if (top.slot != ax.mark_slot or top.depth != ax.depth) return error.UnbalancedArenaMark;
                    const global_depth: u16 = @intCast(active_arena.marks.items.len - 1);
                    switch (ax.mode) {
                        .reset => {
                            self.poisonArenaDepth(active_arena.id, global_depth);
                            active_arena.arena.reset(top.saved, self.host.rocOps());
                            _ = active_arena.marks.pop();
                        },
                        .reset_retaining_first_slab => {
                            self.poisonArenaDepth(active_arena.id, global_depth);
                            active_arena.arena.resetRetainingFirstSlab(top.saved, self.host.rocOps());
                        },
                        .deinit => {
                            if (info.takes_caller_arena) return error.UnbalancedArenaMark;
                            self.poisonArenaDepth(active_arena.id, 0);
                            active_arena.arena.deinit(self.host.rocOps());
                            _ = active_arena.marks.pop();
                        },
                    }
                    cur = ax.next;
                },
                .join => |j| {
                    cur = j.remainder;
                },
                .jump => |j| {
                    cur = join_bodies.get(j.target).?;
                },
                .switch_stmt => |sw| {
                    const cv = (locals.get(sw.cond) orelse return error.UninitializedRead).u64_val;
                    const branches = self.store.getCFSwitchBranches(sw.branches);
                    var matched: ?CFStmtId = null;
                    for (0..branches.len) |bi| {
                        const br = GuardedList.at(branches, bi);
                        if (br.value == cv) {
                            matched = br.body;
                            break;
                        }
                    }
                    cur = matched orelse sw.default_branch;
                },
                .ret => |r| {
                    if (active_arena.marks.items.len != frame_mark_base) return error.UnbalancedArenaMark;
                    return locals.get(r.value) orelse return error.UninitializedRead;
                },
                .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {
                    if (active_arena.marks.items.len != frame_mark_base) return error.UnbalancedArenaMark;
                    return error.Crashed;
                },
                .assign_call_erased,
                .assign_packed_erased_fn,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .dyn,
                => return error.UnsupportedStmt,
            }
        }
    }

    fn runRootU64(self: *ArenaLirVm, proc_id: LirProcSpecId, arg_vals: []const u64) VmError!VmStats {
        const vals = try self.allocator.alloc(Val, arg_vals.len);
        defer self.allocator.free(vals);
        for (arg_vals, 0..) |x, i| vals[i] = .{ .u64_val = x };

        const res = try self.evalProc(proc_id, vals, null);
        var live_heap: usize = 0;
        for (self.heap_objs.items) |ho| {
            if (ho.alive or ho.rc != 0) live_heap += 1;
        }
        if (live_heap != 0) return error.HeapLeakDetected;
        if (self.host.live_bytes != 0 or self.host.live_slabs.count() != 0) return error.ArenaSlabLeakDetected;

        return .{
            .result = res.u64_val,
            .heap_allocs = self.heap_allocs,
            .arena_allocs = self.arena_allocs,
            .stack_allocs = self.stack_allocs,
            .rc_ops = self.rc_ops,
            .live_heap_objs = live_heap,
            .live_slab_bytes = self.host.live_bytes,
            .peak_slab_bytes = self.host.peak_bytes,
        };
    }
};

// Compact LIR Builder Helpers

const Builder = struct {
    store: *LirStore,
    layouts: *layout_mod.Store,
    next_identity: u32 = 1,

    fn local(self: *Builder, layout_idx: layout_mod.Idx) Allocator.Error!LocalId {
        return try self.store.addLocal(.{ .layout_idx = layout_idx });
    }

    fn stmt(self: *Builder, cf: LIR.CFStmt) Allocator.Error!CFStmtId {
        return try self.store.addCFStmt(cf, .test_fixture);
    }

    fn ll(self: *Builder, target: LocalId, op: LIR.LowLevel, args: []const LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
        return try self.stmt(.{ .assign_low_level = .{
            .target = target,
            .op = op,
            .rc_effect = try self.store.addRcEffect(op.rcEffect()),
            .args = try self.store.addLocalSpan(args),
            .next = next,
        } });
    }

    fn litU64(self: *Builder, target: LocalId, value: u64, next: CFStmtId) Allocator.Error!CFStmtId {
        return try self.stmt(.{ .assign_literal = .{
            .target = target,
            .value = .{ .i64_literal = .{ .value = @bitCast(value), .layout_idx = .u64 } },
            .next = next,
        } });
    }

    fn addProc(
        self: *Builder,
        args: []const LocalId,
        frame_locals: []const LocalId,
        body: CFStmtId,
        ret_layout: layout_mod.Idx,
    ) Allocator.Error!LirProcSpecId {
        const id = self.next_identity;
        self.next_identity += 1;
        // Sort & deduplicate frame_locals to satisfy LirStore invariants.
        const sorted = try self.store.allocator.dupe(LocalId, frame_locals);
        defer self.store.allocator.free(sorted);
        std.mem.sort(LocalId, sorted, {}, struct {
            fn lt(_: void, a: LocalId, b: LocalId) bool {
                return @backingInt(a) < @backingInt(b);
            }
        }.lt);
        var unique_len: usize = 0;
        for (sorted) |l| {
            if (unique_len == 0 or sorted[unique_len - 1] != l) {
                sorted[unique_len] = l;
                unique_len += 1;
            }
        }
        return try self.store.addProcSpec(.{
            .name = self.store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(id),
            .args = try self.store.addLocalSpan(args),
            .frame_locals = try self.store.addLocalSpan(sorted[0..unique_len]),
            .body = .some(body),
            .ret_layout = ret_layout,
        }, .none);
    }
};

// Flagship End-to-End `binary_trees` Builder
// Tree := [Leaf, Node(Box({ left: Tree, item: U64, right: Tree }))]
// make_tree(depth, item) -> Tree
// check_tree(t: Tree) -> U64
// run(max_depth, iters) -> U64:
//   long_lived = make_tree(max_depth, 0)
//   acc = 0
//   for k in 0..iters:
//     t = make_tree(max_depth, k + 1)
//     acc = acc + check_tree(t)
//   return acc + check_tree(long_lived)

const BinaryTreesFixture = struct {
    store: LirStore,
    layouts: layout_mod.Store,
    make_tree: LirProcSpecId,
    check_tree: LirProcSpecId,
    run_proc: LirProcSpecId,

    fn build(allocator: Allocator) Allocator.Error!BinaryTreesFixture {
        var store = LirStore.init(allocator);
        errdefer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        errdefer layouts.deinit();

        // Build recursive Tree layout:
        // Tree = tag_union { 0: zst (Leaf), 1: Box(NodeStruct) }
        // NodeStruct = struct { left: Tree, item: u64, right: Tree }
        const placeholder_box = try layouts.insertBox(.u64);
        const tree_idx = try layouts.putTagUnion(&.{ .zst, placeholder_box });
        const node_struct_idx = try layouts.putNominalStructFields(&.{
            .{ .index = 0, .layout = tree_idx },
            .{ .index = 1, .layout = .u64 },
            .{ .index = 2, .layout = tree_idx },
        });
        const box_node_idx = try layouts.insertBox(node_struct_idx);
        const tree_tag_idx = try layouts.putTagUnion(&.{ .zst, box_node_idx });
        // Tie recursive knot: overwrite placeholder `tree_idx` with the recursive tag union layout.
        layouts.layouts.set(@fromBackingInt(@as(u32, @backingInt(tree_idx))), layouts.getLayout(tree_tag_idx));
        const final_tree_idx = tree_idx;

        var b: Builder = .{ .store = &store, .layouts = &layouts };

        // Pre-reserve proc IDs for recursive calls.
        const make_depth = try b.local(.u64);
        const make_item = try b.local(.u64);
        const make_proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(101),
            .args = try store.addLocalSpan(&.{ make_depth, make_item }),
            .frame_locals = try store.addLocalSpan(&.{ make_depth, make_item }),
            .body = .none,
            .ret_layout = final_tree_idx,
        }, .none);

        const chk_tree = try b.local(final_tree_idx);
        const check_proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(102),
            .args = try store.addLocalSpan(&.{chk_tree}),
            .frame_locals = try store.addLocalSpan(&.{chk_tree}),
            .body = .none,
            .ret_layout = .u64,
        }, .none);

        // Fill `make_tree(depth, item) -> Tree`:
        {
            const c0 = try b.local(.u64);
            const c1 = try b.local(.u64);
            const is_zero = try b.local(.bool);
            const leaf_val = try b.local(final_tree_idx);
            const d_sub = try b.local(.u64);
            const item_l = try b.local(.u64);
            const item_r = try b.local(.u64);
            const left = try b.local(final_tree_idx);
            const right = try b.local(final_tree_idx);
            const node_s = try b.local(node_struct_idx);
            const boxed = try b.local(box_node_idx);
            const node_tag = try b.local(final_tree_idx);

            const s_leaf_ret = try b.stmt(.{ .ret = .{ .value = leaf_val } });
            const s_leaf = try b.stmt(.{ .assign_tag = .{
                .target = leaf_val,
                .variant_index = 0,
                .discriminant = 0,
                .payload = null,
                .next = s_leaf_ret,
            } });

            const s_node_ret = try b.stmt(.{ .ret = .{ .value = node_tag } });
            const s_node_tag = try b.stmt(.{ .assign_tag = .{
                .target = node_tag,
                .variant_index = 1,
                .discriminant = 1,
                .payload = boxed,
                .next = s_node_ret,
            } });
            const s_box = try b.ll(boxed, .box_box, &.{node_s}, s_node_tag);
            const s_struct = try b.stmt(.{ .assign_struct = .{
                .target = node_s,
                .fields = try store.addLocalSpan(&.{ left, make_item, right }),
                .next = s_box,
            } });
            const s_call_r = try b.stmt(.{ .assign_call = .{
                .target = right,
                .proc = make_proc,
                .args = try store.addLocalSpan(&.{ d_sub, item_r }),
                .next = s_struct,
            } });
            const s_call_l = try b.stmt(.{ .assign_call = .{
                .target = left,
                .proc = make_proc,
                .args = try store.addLocalSpan(&.{ d_sub, item_l }),
                .next = s_call_r,
            } });
            const s_item_r = try b.ll(item_r, .num_int_add_wrap, &.{ item_l, c1 }, s_call_l);
            const s_item_l = try b.ll(item_l, .num_int_add_wrap, &.{ make_item, make_item }, s_item_r);
            const s_d_sub = try b.ll(d_sub, .num_int_sub_wrap, &.{ make_depth, c1 }, s_item_l);
            const s_c1 = try b.litU64(c1, 1, s_d_sub);

            const s_sw = try b.stmt(.{ .switch_stmt = .{
                .cond = is_zero,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_leaf }}),
                .default_branch = s_c1,
            } });
            const s_cmp = try b.ll(is_zero, .num_is_eq, &.{ make_depth, c0 }, s_sw);
            const s_c0 = try b.litU64(c0, 0, s_cmp);

            const frame = try store.addLocalSpan(&.{ make_depth, make_item, c0, c1, is_zero, leaf_val, d_sub, item_l, item_r, left, right, node_s, boxed, node_tag });
            store.getProcSpecPtr(make_proc).frame_locals = frame;
            store.getProcSpecPtr(make_proc).body = .some(s_c0);
        }

        // Fill `check_tree(t: Tree) -> U64`:
        {
            const disc = try b.local(.u8);
            const one = try b.local(.u64);
            const boxed = try b.local(box_node_idx);
            const node_s = try b.local(node_struct_idx);
            const left = try b.local(final_tree_idx);
            const item = try b.local(.u64);
            const right = try b.local(final_tree_idx);
            const sum_l = try b.local(.u64);
            const sum_r = try b.local(.u64);
            const tmp1 = try b.local(.u64);
            const total = try b.local(.u64);

            const s_leaf_ret = try b.stmt(.{ .ret = .{ .value = one } });
            const s_one = try b.litU64(one, 1, s_leaf_ret);

            const s_node_ret = try b.stmt(.{ .ret = .{ .value = total } });
            const s_tot = try b.ll(total, .num_int_add_wrap, &.{ tmp1, sum_r }, s_node_ret);
            const s_tmp1 = try b.ll(tmp1, .num_int_add_wrap, &.{ item, sum_l }, s_tot);
            const s_call_r = try b.stmt(.{ .assign_call = .{
                .target = sum_r,
                .proc = check_proc,
                .args = try store.addLocalSpan(&.{right}),
                .next = s_tmp1,
            } });
            const s_call_l = try b.stmt(.{ .assign_call = .{
                .target = sum_l,
                .proc = check_proc,
                .args = try store.addLocalSpan(&.{left}),
                .next = s_call_r,
            } });
            const s_f_right = try b.stmt(.{ .assign_ref = .{ .target = right, .op = .field(node_s, 2), .next = s_call_l } });
            const s_f_item = try b.stmt(.{ .assign_ref = .{ .target = item, .op = .field(node_s, 1), .next = s_f_right } });
            const s_f_left = try b.stmt(.{ .assign_ref = .{ .target = left, .op = .field(node_s, 0), .next = s_f_item } });
            const s_unbox = try b.ll(node_s, .box_unbox_borrowed, &.{boxed}, s_f_left);
            const s_payload = try b.stmt(.{ .assign_ref = .{ .target = boxed, .op = .tagPayload(chk_tree, 0, 1, 1), .next = s_unbox } });

            const s_sw = try b.stmt(.{ .switch_stmt = .{
                .cond = disc,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_one }}),
                .default_branch = s_payload,
            } });
            const s_disc = try b.stmt(.{ .assign_ref = .{ .target = disc, .op = .discriminant(chk_tree), .next = s_sw } });

            const frame = try store.addLocalSpan(&.{ chk_tree, disc, one, boxed, node_s, left, item, right, sum_l, sum_r, tmp1, total });
            store.getProcSpecPtr(check_proc).frame_locals = frame;
            store.getProcSpecPtr(check_proc).body = .some(s_disc);
        }

        // Fill `run(max_depth, iters) -> U64`:
        const run_proc = blk: {
            const p_depth = try b.local(.u64);
            const p_iters = try b.local(.u64);
            const c0 = try b.local(.u64);
            const c1 = try b.local(.u64);
            const long_lived = try b.local(final_tree_idx);
            const k = try b.local(.u64);
            const acc = try b.local(.u64);
            const cond = try b.local(.bool);
            const k1 = try b.local(.u64);
            const temp_tree = try b.local(final_tree_idx);
            const chk_t = try b.local(.u64);
            const acc_next = try b.local(.u64);
            const chk_long = try b.local(.u64);
            const final_sum = try b.local(.u64);

            const jid: JoinPointId = @fromBackingInt(1);

            // Exit after loop: `final_sum = acc + check_tree(long_lived); ret final_sum`
            const s_ret = try b.stmt(.{ .ret = .{ .value = final_sum } });
            const s_final = try b.ll(final_sum, .num_int_add_wrap, &.{ acc, chk_long }, s_ret);
            const s_chk_long = try b.stmt(.{ .assign_call = .{
                .target = chk_long,
                .proc = check_proc,
                .args = try store.addLocalSpan(&.{long_lived}),
                .next = s_final,
            } });

            // Loop body true branch: build temp_tree, check, accumulate, loop back
            const s_back_jump = try b.stmt(.{ .jump = .{ .target = jid } });
            const s_set_acc = try b.stmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = s_back_jump } });
            const s_set_k = try b.stmt(.{ .set_local = .{ .target = k, .value = k1, .mode = .initialize_join_param, .next = s_set_acc } });
            const s_acc_add = try b.ll(acc_next, .num_int_add_wrap, &.{ acc, chk_t }, s_set_k);
            const s_chk_t = try b.stmt(.{ .assign_call = .{
                .target = chk_t,
                .proc = check_proc,
                .args = try store.addLocalSpan(&.{temp_tree}),
                .next = s_acc_add,
            } });
            const s_mk_t = try b.stmt(.{ .assign_call = .{
                .target = temp_tree,
                .proc = make_proc,
                .args = try store.addLocalSpan(&.{ p_depth, k1 }),
                .next = s_chk_t,
            } });
            const s_k1 = try b.ll(k1, .num_int_add_wrap, &.{ k, c1 }, s_mk_t);

            const s_sw = try b.stmt(.{ .switch_stmt = .{
                .cond = cond,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_k1 }}),
                .default_branch = s_chk_long,
            } });
            const s_cmp = try b.ll(cond, .num_is_lt, &.{ k, p_iters }, s_sw);

            // Entry jump to loop
            const s_init_jump = try b.stmt(.{ .jump = .{ .target = jid } });
            const s_init_acc = try b.stmt(.{ .set_local = .{ .target = acc, .value = c0, .mode = .initialize_join_param, .next = s_init_jump } });
            const s_init_k = try b.stmt(.{ .set_local = .{ .target = k, .value = c0, .mode = .initialize_join_param, .next = s_init_acc } });
            const s_join = try b.stmt(.{ .join = .{
                .id = jid,
                .params = try store.addLocalSpan(&.{ k, acc }),
                .body = s_cmp,
                .remainder = s_init_k,
            } });
            const s_mk_long = try b.stmt(.{ .assign_call = .{
                .target = long_lived,
                .proc = make_proc,
                .args = try store.addLocalSpan(&.{ p_depth, c0 }),
                .next = s_join,
            } });
            const s_c1 = try b.litU64(c1, 1, s_mk_long);
            const s_c0 = try b.litU64(c0, 0, s_c1);

            break :blk try b.addProc(
                &.{ p_depth, p_iters },
                &.{ p_depth, p_iters, c0, c1, long_lived, k, acc, cond, k1, temp_tree, chk_t, acc_next, chk_long, final_sum },
                s_c0,
                .u64,
            );
        };

        return .{
            .store = store,
            .layouts = layouts,
            .make_tree = make_proc,
            .check_tree = check_proc,
            .run_proc = run_proc,
        };
    }

    fn deinit(self: *BinaryTreesFixture) void {
        self.store.deinit();
        self.layouts.deinit();
    }
};

test "Stage 1B.1 flagship binary_trees: real ARC + ArenaLower + verifyLowered + real ScopedArena O(1) peak memory" {
    const allocator = testing.allocator;

    // 1. Baseline: post-ARC LIR without scoped-arena lowering.
    var base_fix = try BinaryTreesFixture.build(allocator);
    defer base_fix.deinit();
    _ = try Arc.insert(&base_fix.store, &base_fix.layouts, .{ .roots = &.{base_fix.run_proc} });

    var base_vm = ArenaLirVm.init(allocator, &base_fix.store, &base_fix.layouts);
    defer base_vm.deinit();
    const base_4 = try base_vm.runRootU64(base_fix.run_proc, &.{ 5, 4 });
    try testing.expect(base_4.heap_allocs > 0);
    try testing.expect(base_4.rc_ops > 0);
    try testing.expectEqual(@as(usize, 0), base_4.live_heap_objs);

    // 2. Lowered: post-ARC -> ArenaLower.run -> ArenaLower.verifyLowered.
    var opt_fix = try BinaryTreesFixture.build(allocator);
    defer opt_fix.deinit();
    _ = try Arc.insert(&opt_fix.store, &opt_fix.layouts, .{ .roots = &.{opt_fix.run_proc} });

    const stats = try ArenaLower.run(allocator, &opt_fix.store, &opt_fix.layouts);
    try ArenaLower.verifyLowered(allocator, &opt_fix.store, &opt_fix.layouts);

    // Exact structural expectations on `binary_trees`:
    try testing.expectEqual(@as(u32, 1), stats.callee_arena_clones);
    try testing.expect(stats.pass_arena_calls >= 4);
    try testing.expect(stats.elided_rc_stmts > 0);
    try testing.expect(stats.arena_enter_stmts >= 2);
    try testing.expect(stats.arena_exit_stmts >= 3);
    try testing.expectEqual(false, opt_fix.store.procArenaInfo(opt_fix.run_proc).takes_caller_arena);
    try testing.expectEqual(@as(u15, 2), opt_fix.store.procArenaInfo(opt_fix.run_proc).mark_count);
    try testing.expectEqual(false, opt_fix.store.procArenaInfo(opt_fix.check_tree).usesScopedArena());

    // Execute lowered LIR on real ScopedArena VM at iters=4:
    var opt_vm_4 = ArenaLirVm.init(allocator, &opt_fix.store, &opt_fix.layouts);
    defer opt_vm_4.deinit();
    const opt_4 = try opt_vm_4.runRootU64(opt_fix.run_proc, &.{ 5, 4 });

    try testing.expectEqual(base_4.result, opt_4.result);
    try testing.expectEqual(@as(usize, 0), opt_4.heap_allocs);
    try testing.expectEqual(@as(usize, 0), opt_4.rc_ops);
    try testing.expect(opt_4.arena_allocs == base_4.heap_allocs);
    try testing.expectEqual(@as(usize, 0), opt_4.live_heap_objs);
    try testing.expectEqual(@as(usize, 0), opt_4.live_slab_bytes);

    // Execute at iters=40 (10x more iterations, deep trees crossing slabs!) and prove:
    // bit-exact match + 0 heap allocs + 0 RC ops + O(1) peak slab bytes!
    var base_vm_40 = ArenaLirVm.init(allocator, &base_fix.store, &base_fix.layouts);
    defer base_vm_40.deinit();
    const base_40 = try base_vm_40.runRootU64(base_fix.run_proc, &.{ 6, 40 });

    var opt_vm_40 = ArenaLirVm.init(allocator, &opt_fix.store, &opt_fix.layouts);
    defer opt_vm_40.deinit();
    const opt_40 = try opt_vm_40.runRootU64(opt_fix.run_proc, &.{ 6, 40 });

    try testing.expectEqual(base_40.result, opt_40.result);
    try testing.expectEqual(@as(usize, 0), opt_40.heap_allocs);
    try testing.expectEqual(@as(usize, 0), opt_40.rc_ops);
    try testing.expectEqual(@as(usize, 0), opt_40.live_slab_bytes);

    // Also run depth=6, iters=4 and verify peak_slab_bytes at iters=40 == peak_slab_bytes at iters=4!
    var opt_vm_d6_4 = ArenaLirVm.init(allocator, &opt_fix.store, &opt_fix.layouts);
    defer opt_vm_d6_4.deinit();
    const opt_d6_4 = try opt_vm_d6_4.runRootU64(opt_fix.run_proc, &.{ 6, 4 });
    try testing.expectEqual(opt_d6_4.peak_slab_bytes, opt_40.peak_slab_bytes);
}

// Compositional Typed LIR Random Program Generator (AGENTS.md: small constructs composed randomly)

const FuzzProgram = struct {
    store: LirStore,
    layouts: layout_mod.Store,
    root_proc: LirProcSpecId,

    fn deinit(self: *FuzzProgram) void {
        self.store.deinit();
        self.layouts.deinit();
    }
};

/// Generate a random well-typed multi-procedure LIR program by composing small typed
/// constructs (boxes, lists, nested boxes, tag unions, helper builders, read-only readers,
/// branches, early returns, 1-2 level counted loops, and mixed heap/arena merges).
fn buildRandomTypedProgram(allocator: Allocator, seed: u64) Allocator.Error!FuzzProgram {
    var prng = std.Random.DefaultPrng.init(seed);
    const rand = prng.random();

    var store = LirStore.init(allocator);
    errdefer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
    errdefer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);
    const pair_struct = try layouts.putNominalStructFields(&.{
        .{ .index = 0, .layout = .u64 },
        .{ .index = 1, .layout = .u64 },
    });
    const box_pair = try layouts.insertBox(pair_struct);
    const list_u64 = try layouts.insertList(.u64);
    const box_list = try layouts.insertBox(list_u64);
    const opt_box_u64 = try layouts.putTagUnion(&.{ .zst, box_u64 });

    var b: Builder = .{ .store = &store, .layouts = &layouts };

    // Helper 1: pure builder `make_box(x) -> Box(U64)` (caller-arena eligible!).
    const helper_make_box = blk: {
        const px = try b.local(.u64);
        const c = try b.local(.u64);
        const v = try b.local(.u64);
        const bx = try b.local(box_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = bx } });
        const s_box = try b.ll(bx, .box_box, &.{v}, s_ret);
        const s_add = try b.ll(v, .num_int_add_wrap, &.{ px, c }, s_box);
        const s_c = try b.litU64(c, 1 + (rand.int(u64) % 13), s_add);
        break :blk try b.addProc(&.{px}, &.{ px, c, v, bx }, s_c, box_u64);
    };

    // Helper 2: pure builder `make_list(x, y) -> List(U64)` (caller-arena eligible!).
    const helper_make_list = blk: {
        const px = try b.local(.u64);
        const py = try b.local(.u64);
        const lst = try b.local(list_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = lst } });
        const s_lst = try b.stmt(.{ .assign_list = .{
            .target = lst,
            .elems = try store.addLocalSpan(&.{ px, py }),
            .next = s_ret,
        } });
        break :blk try b.addProc(&.{ px, py }, &.{ px, py, lst }, s_lst, list_u64);
    };

    // Helper 3: read-only inspector `read_box(b: Box(U64)) -> U64` (zero RC after ARC!).
    const helper_read_box = blk: {
        const pb = try b.local(box_u64);
        const val = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = val } });
        const s_unbox = try b.ll(val, .box_unbox_borrowed, &.{pb}, s_ret);
        break :blk try b.addProc(&.{pb}, &.{ pb, val }, s_unbox, .u64);
    };

    // Helper 4: read-only inspector `read_list(l: List(U64)) -> U64` (zero RC after ARC!).
    const helper_read_list = blk: {
        const pl = try b.local(list_u64);
        const c0 = try b.local(.u64);
        const n = try b.local(.u64);
        const e0 = try b.local(.u64);
        const out = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = out } });
        const s_add = try b.ll(out, .num_int_add_wrap, &.{ n, e0 }, s_ret);
        const s_get = try b.ll(e0, .list_get_unsafe, &.{ pl, c0 }, s_add);
        const s_len = try b.ll(n, .list_len, &.{pl}, s_get);
        const s_c0 = try b.litU64(c0, 0, s_len);
        break :blk try b.addProc(&.{pl}, &.{ pl, c0, n, e0, out }, s_c0, .u64);
    };

    // Helper 5: read-only nested inspector `read_box_list(bl: Box(List(U64))) -> U64`.
    const helper_read_box_list = blk: {
        const pbl = try b.local(box_list);
        const inner = try b.local(list_u64);
        const res = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = res } });
        const s_call = try b.stmt(.{ .assign_call = .{
            .target = res,
            .proc = helper_read_list,
            .args = try store.addLocalSpan(&.{inner}),
            .next = s_ret,
        } });
        const s_unbox = try b.ll(inner, .box_unbox_borrowed, &.{pbl}, s_call);
        break :blk try b.addProc(&.{pbl}, &.{ pbl, inner, res }, s_unbox, .u64);
    };

    // Helper 6: returning passthrough `id_box(b: Box(U64)) -> Box(U64)` (returns param ->
    // forces ARC to keep ownership or retain, testing parameter-return alias edges!).
    const helper_id_box = blk: {
        const pb = try b.local(box_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = pb } });
        break :blk try b.addProc(&.{pb}, &.{pb}, s_ret, box_u64);
    };

    // Build root proc by randomly composing small typed blocks into an accumulator `acc`.
    var frame = std.ArrayList(LocalId).empty;
    defer frame.deinit(allocator);

    const p_in = try b.local(.u64);
    const acc = try b.local(.u64);
    try frame.appendSlice(allocator, &.{ p_in, acc });

    const s_final_ret = try b.stmt(.{ .ret = .{ .value = acc } });
    var tail = s_final_ret;

    // Keep track of an optional outer-scope promoted container that stays alive across loops!
    var outer_box: ?LocalId = null;
    if (rand.boolean()) {
        const ob = try b.local(box_u64);
        const ov = try b.local(.u64);
        const new_acc = try b.local(.u64);
        try frame.appendSlice(allocator, &.{ ob, ov, new_acc });
        const s_set = try b.stmt(.{ .set_local = .{ .target = acc, .value = new_acc, .mode = .replace_existing, .next = tail } });
        const s_add = try b.ll(new_acc, .num_int_add_wrap, &.{ acc, ov }, s_set);
        const s_rd = try b.stmt(.{ .assign_call = .{
            .target = ov,
            .proc = helper_read_box,
            .args = try store.addLocalSpan(&.{ob}),
            .next = s_add,
        } });
        tail = s_rd;
        outer_box = ob;
    }

    var next_jid: u32 = 0;

    // Emit 2..5 random compositional fragments (working backwards from `tail`).
    const num_frags: usize = 2 + (rand.int(usize) % 4);
    for (0..num_frags) |_| {
        const kind = rand.int(u8) % 10;
        switch (kind) {
            0 => {
                // Non-escaping `box_box` or `box_alloc_zeroed` (stack_promote) + read.
                const bx = try b.local(box_u64);
                const v = try b.local(.u64);
                const na = try b.local(.u64);
                try frame.appendSlice(allocator, &.{ bx, v, na });
                const s_set = try b.stmt(.{ .set_local = .{ .target = acc, .value = na, .mode = .replace_existing, .next = tail } });
                const s_add = try b.ll(na, .num_int_add_wrap, &.{ acc, v }, s_set);
                const s_rd = if (rand.boolean())
                    try b.ll(v, .box_unbox_borrowed, &.{bx}, s_add)
                else
                    try b.stmt(.{ .assign_call = .{ .target = v, .proc = helper_read_box, .args = try store.addLocalSpan(&.{bx}), .next = s_add } });
                if (rand.boolean()) {
                    tail = try b.ll(bx, .box_box, &.{acc}, s_rd);
                } else {
                    tail = try b.ll(bx, .box_alloc_zeroed, &.{}, s_rd);
                }
            },
            1 => {
                // Non-escaping `assign_list` or `list_with_capacity` (proc_scoped_arena) + read.
                const lst = try b.local(list_u64);
                const c = try b.local(.u64);
                const v = try b.local(.u64);
                const na = try b.local(.u64);
                try frame.appendSlice(allocator, &.{ lst, c, v, na });
                const s_set = try b.stmt(.{ .set_local = .{ .target = acc, .value = na, .mode = .replace_existing, .next = tail } });
                const s_add = try b.ll(na, .num_int_add_wrap, &.{ acc, v }, s_set);
                if (rand.boolean()) {
                    const s_rd = try b.stmt(.{ .assign_call = .{ .target = v, .proc = helper_read_list, .args = try store.addLocalSpan(&.{lst}), .next = s_add } });
                    const s_lst = try b.stmt(.{ .assign_list = .{ .target = lst, .elems = try store.addLocalSpan(&.{ acc, c }), .next = s_rd } });
                    tail = try b.litU64(c, 3 + (rand.int(u64) % 17), s_lst);
                } else {
                    const s_rd = try b.ll(v, .list_len, &.{lst}, s_add);
                    const s_lst = try b.ll(lst, .list_with_capacity, &.{c}, s_rd);
                    tail = try b.litU64(c, 1 + (rand.int(u64) % 8), s_lst);
                }
            },
            2 => {
                // Nested `Box(List(U64))` via `helper_make_list` + `box_box` + `helper_read_box_list`.
                const lst = try b.local(list_u64);
                const bl = try b.local(box_list);
                const v = try b.local(.u64);
                const na = try b.local(.u64);
                try frame.appendSlice(allocator, &.{ lst, bl, v, na });
                const s_set = try b.stmt(.{ .set_local = .{ .target = acc, .value = na, .mode = .replace_existing, .next = tail } });
                const s_add = try b.ll(na, .num_int_add_wrap, &.{ acc, v }, s_set);
                const s_rd = try b.stmt(.{ .assign_call = .{ .target = v, .proc = helper_read_box_list, .args = try store.addLocalSpan(&.{bl}), .next = s_add } });
                const s_bx = try b.ll(bl, .box_box, &.{lst}, s_rd);
                tail = try b.stmt(.{ .assign_call = .{ .target = lst, .proc = helper_make_list, .args = try store.addLocalSpan(&.{ acc, p_in }), .next = s_bx } });
            },
            3 => {
                // `Box({ U64, U64 })` + `assign_ref(.field)`.
                const pr = try b.local(pair_struct);
                const bp = try b.local(box_pair);
                const up = try b.local(pair_struct);
                const f0 = try b.local(.u64);
                const f1 = try b.local(.u64);
                const sm = try b.local(.u64);
                const na = try b.local(.u64);
                try frame.appendSlice(allocator, &.{ pr, bp, up, f0, f1, sm, na });
                const s_set = try b.stmt(.{ .set_local = .{ .target = acc, .value = na, .mode = .replace_existing, .next = tail } });
                const s_add = try b.ll(na, .num_int_add_wrap, &.{ acc, sm }, s_set);
                const s_sm = try b.ll(sm, .num_int_add_wrap, &.{ f0, f1 }, s_add);
                const s_f1 = try b.stmt(.{ .assign_ref = .{ .target = f1, .op = .field(up, 1), .next = s_sm } });
                const s_f0 = try b.stmt(.{ .assign_ref = .{ .target = f0, .op = .field(up, 0), .next = s_f1 } });
                const s_ub = try b.ll(up, .box_unbox_borrowed, &.{bp}, s_f0);
                const s_bx = try b.ll(bp, .box_box, &.{pr}, s_ub);
                tail = try b.stmt(.{ .assign_struct = .{ .target = pr, .fields = try store.addLocalSpan(&.{ acc, p_in }), .next = s_bx } });
            },
            4 => {
                // Counted loop (`join`/`jump`) with loop-local arena allocation (`helper_make_list`
                // or `assign_list` or `helper_make_box`) dead at backedge & exit!
                const jid: JoinPointId = @fromBackingInt(next_jid);
                next_jid += 1;
                const k = try b.local(.u64);
                const lim = try b.local(.u64);
                const c0 = try b.local(.u64);
                const c1 = try b.local(.u64);
                const cond = try b.local(.bool);
                const k1 = try b.local(.u64);
                const na = try b.local(.u64);
                const v = try b.local(.u64);
                try frame.appendSlice(allocator, &.{ k, lim, c0, c1, cond, k1, na, v });

                const s_back = try b.stmt(.{ .jump = .{ .target = jid } });
                const s_set_k = try b.stmt(.{ .set_local = .{ .target = k, .value = k1, .mode = .initialize_join_param, .next = s_back } });
                const s_set_a = try b.stmt(.{ .set_local = .{ .target = acc, .value = na, .mode = .initialize_join_param, .next = s_set_k } });
                const s_na = try b.ll(na, .num_int_add_wrap, &.{ acc, v }, s_set_a);

                const loop_alloc_choice = rand.int(u8) % 3;
                const body_mid = if (loop_alloc_choice == 0) mblk: {
                    const lst = try b.local(list_u64);
                    try frame.append(allocator, lst);
                    const s_rd = try b.stmt(.{ .assign_call = .{ .target = v, .proc = helper_read_list, .args = try store.addLocalSpan(&.{lst}), .next = s_na } });
                    break :mblk try b.stmt(.{ .assign_list = .{ .target = lst, .elems = try store.addLocalSpan(&.{ k, acc }), .next = s_rd } });
                } else if (loop_alloc_choice == 1) mblk: {
                    const lst = try b.local(list_u64);
                    try frame.append(allocator, lst);
                    const s_rd = try b.stmt(.{ .assign_call = .{ .target = v, .proc = helper_read_list, .args = try store.addLocalSpan(&.{lst}), .next = s_na } });
                    break :mblk try b.stmt(.{ .assign_call = .{ .target = lst, .proc = helper_make_list, .args = try store.addLocalSpan(&.{ k, acc }), .next = s_rd } });
                } else mblk: {
                    const bx = try b.local(box_u64);
                    try frame.append(allocator, bx);
                    const s_rd = try b.stmt(.{ .assign_call = .{ .target = v, .proc = helper_read_box, .args = try store.addLocalSpan(&.{bx}), .next = s_na } });
                    break :mblk try b.stmt(.{ .assign_call = .{ .target = bx, .proc = helper_make_box, .args = try store.addLocalSpan(&.{k}), .next = s_rd } });
                };

                const s_k1 = try b.ll(k1, .num_int_add_wrap, &.{ k, c1 }, body_mid);
                const s_sw = try b.stmt(.{ .switch_stmt = .{
                    .cond = cond,
                    .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_k1 }}),
                    .default_branch = tail,
                } });
                const s_cmp = try b.ll(cond, .num_is_lt, &.{ k, lim }, s_sw);
                const s_entry_j = try b.stmt(.{ .jump = .{ .target = jid } });
                const s_init_k = try b.stmt(.{ .set_local = .{ .target = k, .value = c0, .mode = .initialize_join_param, .next = s_entry_j } });
                const s_join = try b.stmt(.{ .join = .{
                    .id = jid,
                    .params = try store.addLocalSpan(&.{ k, acc }),
                    .body = s_cmp,
                    .remainder = s_init_k,
                } });
                const s_c1 = try b.litU64(c1, 1, s_join);
                const s_c0 = try b.litU64(c0, 0, s_c1);
                tail = try b.litU64(lim, 2 + (rand.int(u64) % 4), s_c0);
            },
            5 => {
                // Counted loop carrying a `Box(U64)` ACROSS its backedge (MUST stay `.heap`
                // and keep its ARC statements!).
                const jid: JoinPointId = @fromBackingInt(next_jid);
                next_jid += 1;
                const k = try b.local(.u64);
                const lim = try b.local(.u64);
                const c0 = try b.local(.u64);
                const c1 = try b.local(.u64);
                const cond = try b.local(.bool);
                const k1 = try b.local(.u64);
                const carried = try b.local(box_u64);
                const init_bx = try b.local(box_u64);
                const next_bx = try b.local(box_u64);
                const old_v = try b.local(.u64);
                const sum_v = try b.local(.u64);
                const fin_v = try b.local(.u64);
                const na = try b.local(.u64);
                try frame.appendSlice(allocator, &.{ k, lim, c0, c1, cond, k1, carried, init_bx, next_bx, old_v, sum_v, fin_v, na });

                const s_after_set = try b.stmt(.{ .set_local = .{ .target = acc, .value = na, .mode = .replace_existing, .next = tail } });
                const s_after_add = try b.ll(na, .num_int_add_wrap, &.{ acc, fin_v }, s_after_set);
                const s_after_rd = try b.ll(fin_v, .box_unbox_borrowed, &.{carried}, s_after_add);

                const s_back = try b.stmt(.{ .jump = .{ .target = jid } });
                const s_set_c = try b.stmt(.{ .set_local = .{ .target = carried, .value = next_bx, .mode = .initialize_join_param, .next = s_back } });
                const s_set_k = try b.stmt(.{ .set_local = .{ .target = k, .value = k1, .mode = .initialize_join_param, .next = s_set_c } });
                const s_mk_next = try b.ll(next_bx, .box_box, &.{sum_v}, s_set_k);
                const s_sum_v = try b.ll(sum_v, .num_int_add_wrap, &.{ old_v, k1 }, s_mk_next);
                const s_rd_old = try b.ll(old_v, .box_unbox_borrowed, &.{carried}, s_sum_v);
                const s_k1 = try b.ll(k1, .num_int_add_wrap, &.{ k, c1 }, s_rd_old);

                const s_sw = try b.stmt(.{ .switch_stmt = .{
                    .cond = cond,
                    .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_k1 }}),
                    .default_branch = s_after_rd,
                } });
                const s_cmp = try b.ll(cond, .num_is_lt, &.{ k, lim }, s_sw);
                const s_entry_j = try b.stmt(.{ .jump = .{ .target = jid } });
                const s_init_c = try b.stmt(.{ .set_local = .{ .target = carried, .value = init_bx, .mode = .initialize_join_param, .next = s_entry_j } });
                const s_init_k = try b.stmt(.{ .set_local = .{ .target = k, .value = c0, .mode = .initialize_join_param, .next = s_init_c } });
                const s_mk_init = try b.ll(init_bx, .box_box, &.{acc}, s_init_k);
                const s_join = try b.stmt(.{ .join = .{
                    .id = jid,
                    .params = try store.addLocalSpan(&.{ k, carried }),
                    .body = s_cmp,
                    .remainder = s_mk_init,
                } });
                const s_c1 = try b.litU64(c1, 1, s_join);
                const s_c0 = try b.litU64(c0, 0, s_c1);
                tail = try b.litU64(lim, 2 + (rand.int(u64) % 3), s_c0);
            },
            6 => {
                // Tag union `[None, Some(Box(U64))]` across a branch (merging `None` and `Some(bx)`
                // via `join` param!) + discriminant switch + read payload.
                const jid: JoinPointId = @fromBackingInt(next_jid);
                next_jid += 1;
                const c0 = try b.local(.u64);
                const cond = try b.local(.bool);
                const opt_v = try b.local(opt_box_u64);
                const bx = try b.local(box_u64);
                const tag_some = try b.local(opt_box_u64);
                const tag_none = try b.local(opt_box_u64);
                const disc = try b.local(.u8);
                const p_bx = try b.local(box_u64);
                const pv = try b.local(.u64);
                const na = try b.local(.u64);
                try frame.appendSlice(allocator, &.{ c0, cond, opt_v, bx, tag_some, tag_none, disc, p_bx, pv, na });

                const s_set_a = try b.stmt(.{ .set_local = .{ .target = acc, .value = na, .mode = .replace_existing, .next = tail } });
                const s_add = try b.ll(na, .num_int_add_wrap, &.{ acc, pv }, s_set_a);
                const s_ub = try b.ll(pv, .box_unbox_borrowed, &.{p_bx}, s_add);
                const s_pl = try b.stmt(.{ .assign_ref = .{ .target = p_bx, .op = .tagPayload(opt_v, 0, 1, 1), .next = s_ub } });
                const s_dsw = try b.stmt(.{ .switch_stmt = .{
                    .cond = disc,
                    .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_pl }}),
                    .default_branch = tail,
                } });
                const s_disc = try b.stmt(.{ .assign_ref = .{ .target = disc, .op = .discriminant(opt_v), .next = s_dsw } });

                const s_j_some = try b.stmt(.{ .jump = .{ .target = jid } });
                const s_set_some = try b.stmt(.{ .set_local = .{ .target = opt_v, .value = tag_some, .mode = .initialize_join_param, .next = s_j_some } });
                const s_mk_some = try b.stmt(.{ .assign_tag = .{ .target = tag_some, .variant_index = 1, .discriminant = 1, .payload = bx, .next = s_set_some } });
                const s_mk_bx = try b.stmt(.{ .assign_call = .{ .target = bx, .proc = helper_make_box, .args = try store.addLocalSpan(&.{acc}), .next = s_mk_some } });

                const s_j_none = try b.stmt(.{ .jump = .{ .target = jid } });
                const s_set_none = try b.stmt(.{ .set_local = .{ .target = opt_v, .value = tag_none, .mode = .initialize_join_param, .next = s_j_none } });
                const s_mk_none = try b.stmt(.{ .assign_tag = .{ .target = tag_none, .variant_index = 0, .discriminant = 0, .payload = null, .next = s_set_none } });

                const s_sw = try b.stmt(.{ .switch_stmt = .{
                    .cond = cond,
                    .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_mk_none }}),
                    .default_branch = s_mk_bx,
                } });
                const s_cmp = try b.ll(cond, .num_is_eq, &.{ p_in, c0 }, s_sw);
                const s_c0 = try b.litU64(c0, rand.int(u64) % 3, s_cmp);
                tail = try b.stmt(.{ .join = .{
                    .id = jid,
                    .params = try store.addLocalSpan(&.{opt_v}),
                    .body = s_disc,
                    .remainder = s_c0,
                } });
            },
            7 => {
                // Passthrough `helper_id_box(box_box(acc))` + read (tests parameter-returning
                // callee alias edge).
                const bx1 = try b.local(box_u64);
                const bx2 = try b.local(box_u64);
                const v = try b.local(.u64);
                const na = try b.local(.u64);
                try frame.appendSlice(allocator, &.{ bx1, bx2, v, na });
                const s_set = try b.stmt(.{ .set_local = .{ .target = acc, .value = na, .mode = .replace_existing, .next = tail } });
                const s_add = try b.ll(na, .num_int_add_wrap, &.{ acc, v }, s_set);
                const s_rd = try b.ll(v, .box_unbox_borrowed, &.{bx2}, s_add);
                const s_id = try b.stmt(.{ .assign_call = .{ .target = bx2, .proc = helper_id_box, .args = try store.addLocalSpan(&.{bx1}), .next = s_rd } });
                tail = try b.ll(bx1, .box_box, &.{acc}, s_id);
            },
            8 => {
                // Nested 2-level counted loops with active `loop_iter_arena` at BOTH depths!
                const j_out: JoinPointId = @fromBackingInt(next_jid);
                next_jid += 1;
                const j_in: JoinPointId = @fromBackingInt(next_jid);
                next_jid += 1;

                const ko = try b.local(.u64);
                const ki = try b.local(.u64);
                const lim_o = try b.local(.u64);
                const lim_i = try b.local(.u64);
                const c0 = try b.local(.u64);
                const c1 = try b.local(.u64);
                const cond_o = try b.local(.bool);
                const cond_i = try b.local(.bool);
                const ko1 = try b.local(.u64);
                const ki1 = try b.local(.u64);
                const lst_o = try b.local(list_u64);
                const lst_i = try b.local(list_u64);
                const vo = try b.local(.u64);
                const vi = try b.local(.u64);
                const na1 = try b.local(.u64);
                const na2 = try b.local(.u64);
                try frame.appendSlice(allocator, &.{
                    ko,  ki,  lim_o, lim_i, c0, c1, cond_o, cond_i,
                    ko1, ki1, lst_o, lst_i, vo, vi, na1,    na2,
                });

                // After inner loop finishes, read outer-loop list `lst_o` (proves outer mark
                // stayed intact while inner mark reset on every inner iteration!).
                const s_back_o = try b.stmt(.{ .jump = .{ .target = j_out } });
                const s_set_ko = try b.stmt(.{ .set_local = .{ .target = ko, .value = ko1, .mode = .initialize_join_param, .next = s_back_o } });
                const s_set_ao = try b.stmt(.{ .set_local = .{ .target = acc, .value = na2, .mode = .initialize_join_param, .next = s_set_ko } });
                const s_na2 = try b.ll(na2, .num_int_add_wrap, &.{ acc, vo }, s_set_ao);
                const s_rd_o = try b.stmt(.{ .assign_call = .{ .target = vo, .proc = helper_read_list, .args = try store.addLocalSpan(&.{lst_o}), .next = s_na2 } });
                const s_ko1 = try b.ll(ko1, .num_int_add_wrap, &.{ ko, c1 }, s_rd_o);

                // Inner loop body: allocate inner `lst_i` and read it.
                const s_back_i = try b.stmt(.{ .jump = .{ .target = j_in } });
                const s_set_ki = try b.stmt(.{ .set_local = .{ .target = ki, .value = ki1, .mode = .initialize_join_param, .next = s_back_i } });
                const s_set_ai = try b.stmt(.{ .set_local = .{ .target = acc, .value = na1, .mode = .initialize_join_param, .next = s_set_ki } });
                const s_na1 = try b.ll(na1, .num_int_add_wrap, &.{ acc, vi }, s_set_ai);
                const s_rd_i = try b.stmt(.{ .assign_call = .{ .target = vi, .proc = helper_read_list, .args = try store.addLocalSpan(&.{lst_i}), .next = s_na1 } });
                const s_mk_i = try b.stmt(.{ .assign_list = .{ .target = lst_i, .elems = try store.addLocalSpan(&.{ ko, ki }), .next = s_rd_i } });
                const s_ki1 = try b.ll(ki1, .num_int_add_wrap, &.{ ki, c1 }, s_mk_i);
                const s_sw_i = try b.stmt(.{ .switch_stmt = .{
                    .cond = cond_i,
                    .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_ki1 }}),
                    .default_branch = s_ko1,
                } });
                const s_cmp_i = try b.ll(cond_i, .num_is_lt, &.{ ki, lim_i }, s_sw_i);
                const s_enter_i = try b.stmt(.{ .jump = .{ .target = j_in } });
                const s_init_ki = try b.stmt(.{ .set_local = .{ .target = ki, .value = c0, .mode = .initialize_join_param, .next = s_enter_i } });
                const s_join_i = try b.stmt(.{ .join = .{
                    .id = j_in,
                    .params = try store.addLocalSpan(&.{ ki, acc }),
                    .body = s_cmp_i,
                    .remainder = s_init_ki,
                } });

                // Outer loop allocates `lst_o` BEFORE entering inner loop.
                const s_mk_o = try b.stmt(.{ .assign_list = .{ .target = lst_o, .elems = try store.addLocalSpan(&.{ ko, acc }), .next = s_join_i } });
                const s_sw_o = try b.stmt(.{ .switch_stmt = .{
                    .cond = cond_o,
                    .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_mk_o }}),
                    .default_branch = tail,
                } });
                const s_cmp_o = try b.ll(cond_o, .num_is_lt, &.{ ko, lim_o }, s_sw_o);
                const s_enter_o = try b.stmt(.{ .jump = .{ .target = j_out } });
                const s_init_ko = try b.stmt(.{ .set_local = .{ .target = ko, .value = c0, .mode = .initialize_join_param, .next = s_enter_o } });
                const s_join_o = try b.stmt(.{ .join = .{
                    .id = j_out,
                    .params = try store.addLocalSpan(&.{ ko, acc }),
                    .body = s_cmp_o,
                    .remainder = s_init_ko,
                } });
                const s_c1 = try b.litU64(c1, 1, s_join_o);
                const s_c0 = try b.litU64(c0, 0, s_c1);
                const s_li = try b.litU64(lim_i, 2 + (rand.int(u64) % 2), s_c0);
                tail = try b.litU64(lim_o, 2 + (rand.int(u64) % 2), s_li);
            },
            9 => {
                // Counted loop with an early `ret` exit branch inside an active `loop_iter_arena`.
                const jid: JoinPointId = @fromBackingInt(next_jid);
                next_jid += 1;
                const k = try b.local(.u64);
                const lim = try b.local(.u64);
                const c0 = try b.local(.u64);
                const c1 = try b.local(.u64);
                const trig = try b.local(.u64);
                const cond = try b.local(.bool);
                const early = try b.local(.bool);
                const k1 = try b.local(.u64);
                const lst = try b.local(list_u64);
                const v = try b.local(.u64);
                const na = try b.local(.u64);
                try frame.appendSlice(allocator, &.{ k, lim, c0, c1, trig, cond, early, k1, lst, v, na });

                const s_early_ret = try b.stmt(.{ .ret = .{ .value = na } });
                const s_back = try b.stmt(.{ .jump = .{ .target = jid } });
                const s_set_k = try b.stmt(.{ .set_local = .{ .target = k, .value = k1, .mode = .initialize_join_param, .next = s_back } });
                const s_set_a = try b.stmt(.{ .set_local = .{ .target = acc, .value = na, .mode = .initialize_join_param, .next = s_set_k } });
                const s_early_sw = try b.stmt(.{ .switch_stmt = .{
                    .cond = early,
                    .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_early_ret }}),
                    .default_branch = s_set_a,
                } });
                const s_early_cmp = try b.ll(early, .num_is_eq, &.{ k, trig }, s_early_sw);
                const s_na = try b.ll(na, .num_int_add_wrap, &.{ acc, v }, s_early_cmp);
                const s_rd = try b.stmt(.{ .assign_call = .{ .target = v, .proc = helper_read_list, .args = try store.addLocalSpan(&.{lst}), .next = s_na } });
                const s_mk = try b.stmt(.{ .assign_list = .{ .target = lst, .elems = try store.addLocalSpan(&.{ k, acc }), .next = s_rd } });
                const s_k1 = try b.ll(k1, .num_int_add_wrap, &.{ k, c1 }, s_mk);
                const s_sw = try b.stmt(.{ .switch_stmt = .{
                    .cond = cond,
                    .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_k1 }}),
                    .default_branch = tail,
                } });
                const s_cmp = try b.ll(cond, .num_is_lt, &.{ k, lim }, s_sw);
                const s_entry_j = try b.stmt(.{ .jump = .{ .target = jid } });
                const s_init_k = try b.stmt(.{ .set_local = .{ .target = k, .value = c0, .mode = .initialize_join_param, .next = s_entry_j } });
                const s_join = try b.stmt(.{ .join = .{
                    .id = jid,
                    .params = try store.addLocalSpan(&.{ k, acc }),
                    .body = s_cmp,
                    .remainder = s_init_k,
                } });
                const s_trig = try b.litU64(trig, 1 + (rand.int(u64) % 4), s_join);
                const s_c1 = try b.litU64(c1, 1, s_trig);
                const s_c0 = try b.litU64(c0, 0, s_c1);
                tail = try b.litU64(lim, 3, s_c0);
            },
            else => unreachable, // kind is `rand.int(u8) % 10`
        }
    }

    // If `outer_box` was allocated before the loop fragments, construct it now via `helper_make_box`!
    if (outer_box) |ob| {
        tail = try b.stmt(.{ .assign_call = .{
            .target = ob,
            .proc = helper_make_box,
            .args = try store.addLocalSpan(&.{p_in}),
            .next = tail,
        } });
    }

    // Initialize `acc = p_in`.
    const entry = try b.stmt(.{ .assign_ref = .{ .target = acc, .op = .local(p_in), .next = tail } });

    const root_proc = try b.addProc(&.{p_in}, frame.items, entry, .u64);
    return .{
        .store = store,
        .layouts = layouts,
        .root_proc = root_proc,
    };
}

test "Stage 1B.1 300-seed compositional typed LIR differential fuzzer (real ARC + real ScopedArena)" {
    const allocator = testing.allocator;

    var total_stack: usize = 0;
    var total_proc_arena: usize = 0;
    var total_loop_arena: usize = 0;
    var total_clones: usize = 0;
    var total_elided_rc: usize = 0;
    var total_heap_kept: usize = 0;

    for (0..300) |seed_i| {
        const seed: u64 = 0x1B10_0000 + seed_i;
        const input_val: u64 = seed_i % 5;

        // Baseline: real ARC (with Debug ArcCertify) without ArenaLower.
        var orig = try buildRandomTypedProgram(allocator, seed);
        defer orig.deinit();
        _ = try Arc.insert(&orig.store, &orig.layouts, .{ .roots = &.{orig.root_proc} });

        var orig_vm = ArenaLirVm.init(allocator, &orig.store, &orig.layouts);
        defer orig_vm.deinit();
        const base_stats = try orig_vm.runRootU64(orig.root_proc, &.{input_val});

        // Lowered: real ARC -> ArenaLower.run -> ArenaLower.verifyLowered.
        var opt = try buildRandomTypedProgram(allocator, seed);
        defer opt.deinit();
        _ = try Arc.insert(&opt.store, &opt.layouts, .{ .roots = &.{opt.root_proc} });

        const lower_stats = try ArenaLower.run(allocator, &opt.store, &opt.layouts);
        try ArenaLower.verifyLowered(allocator, &opt.store, &opt.layouts);

        var opt_vm = ArenaLirVm.init(allocator, &opt.store, &opt.layouts);
        defer opt_vm.deinit();
        const opt_stats = try opt_vm.runRootU64(opt.root_proc, &.{input_val});

        // Bit-exact differential output + zero leaks + zero invalid RC/reset accesses!
        try testing.expectEqual(base_stats.result, opt_stats.result);
        try testing.expectEqual(@as(usize, 0), opt_stats.live_heap_objs);
        try testing.expectEqual(@as(usize, 0), opt_stats.live_slab_bytes);

        total_stack += lower_stats.stack_promoted_allocs;
        total_proc_arena += lower_stats.proc_arena_allocs;
        total_loop_arena += lower_stats.loop_arena_allocs;
        total_clones += lower_stats.callee_arena_clones;
        total_elided_rc += lower_stats.elided_rc_stmts;
        total_heap_kept += opt_stats.heap_allocs;
    }

    // Confirm every promotion mechanism AND conservative heap retention were thoroughly exercised.
    try testing.expect(total_stack > 0);
    try testing.expect(total_proc_arena > 0);
    try testing.expect(total_loop_arena > 0);
    try testing.expect(total_clones > 0);
    try testing.expect(total_elided_rc > 0);
    try testing.expect(total_heap_kept > 0);
}

// Adversarial Negative Certifier Tests for `ArenaLower.verifyLowered`

test "verifyLowered rejects unclosed arena at ret and crash terminals" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
    defer layouts.deinit();
    var b: Builder = .{ .store = &store, .layouts = &layouts };

    const x = try b.local(.u64);
    const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
    const s_enter = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_ret } });
    const proc = try b.addProc(&.{x}, &.{x}, s_enter, .u64);
    store.setProcArenaInfo(proc, .{ .takes_caller_arena = false, .mark_count = 1 });

    try testing.expectError(error.UnclosedArenaAtTerminal, ArenaLower.verifyLowered(allocator, &store, &layouts));
}

test "verifyLowered rejects mismatched LIFO arena_exit order" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
    defer layouts.deinit();
    var b: Builder = .{ .store = &store, .layouts = &layouts };

    const x = try b.local(.u64);
    const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
    const s_exit1 = try b.stmt(.{ .arena_exit = .{ .mark_slot = 1, .depth = 1, .mode = .reset, .next = s_ret } });
    // Bug: pops slot 0 while slot 1 is on top!
    const s_exit0 = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .deinit, .next = s_exit1 } });
    const s_enter1 = try b.stmt(.{ .arena_enter = .{ .mark_slot = 1, .depth = 1, .next = s_exit0 } });
    const s_enter0 = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_enter1 } });
    const proc = try b.addProc(&.{x}, &.{x}, s_enter0, .u64);
    store.setProcArenaInfo(proc, .{ .takes_caller_arena = false, .mark_count = 2 });

    try testing.expectError(error.UnbalancedArenaStack, ArenaLower.verifyLowered(allocator, &store, &layouts));
}

test "verifyLowered rejects deinit in takes_caller_arena proc and reset at depth 0 in owning proc" {
    const allocator = testing.allocator;
    // Case A: `.deinit` inside `takes_caller_arena = true` proc.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_exit = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .deinit, .next = s_ret } });
        const s_enter = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_exit } });
        const proc = try b.addProc(&.{x}, &.{x}, s_enter, .u64);
        store.setProcArenaInfo(proc, .{ .takes_caller_arena = true, .mark_count = 1 });

        try testing.expectError(error.InvalidDeinitInCallerArenaProc, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }
    // Case B: `.reset` at depth 0 in arena-owning (`takes_caller_arena = false`) proc.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_exit = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .reset, .next = s_ret } });
        const s_enter = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_exit } });
        const proc = try b.addProc(&.{x}, &.{x}, s_enter, .u64);
        store.setProcArenaInfo(proc, .{ .takes_caller_arena = false, .mark_count = 1 });

        try testing.expectError(error.InvalidResetAtDepthZero, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }
}

test "verifyLowered rejects merge stack mismatch, missing active arena, and invalid stack_frame" {
    const allocator = testing.allocator;
    // Case A: Merge with different mark stacks.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_deinit = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .deinit, .next = s_ret } });
        const s_enter1 = try b.stmt(.{ .arena_enter = .{ .mark_slot = 1, .depth = 1, .next = s_deinit } });
        const s_sw = try b.stmt(.{ .switch_stmt = .{
            .cond = x,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_enter1 }}),
            .default_branch = s_deinit,
        } });
        const s_enter0 = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_sw } });
        const proc = try b.addProc(&.{x}, &.{x}, s_enter0, .u64);
        store.setProcArenaInfo(proc, .{ .takes_caller_arena = false, .mark_count = 2 });

        try testing.expectError(error.MergeArenaStackMismatch, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }
    // Case B: `.scoped_arena` alloc without an active arena.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const list_u64 = try layouts.insertList(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const lst = try b.local(list_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_lst = try b.stmt(.{ .assign_list = .{
            .target = lst,
            .elems = try store.addLocalSpan(&.{x}),
            .storage = .scoped_arena,
            .next = s_ret,
        } });
        _ = try b.addProc(&.{x}, &.{ x, lst }, s_lst, .u64);

        try testing.expectError(error.ScopedArenaAllocWithoutActiveArena, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }
    // Case C: `.stack_frame` stamped on `assign_list`.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const list_u64 = try layouts.insertList(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const lst = try b.local(list_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_lst = try b.stmt(.{ .assign_list = .{
            .target = lst,
            .elems = try store.addLocalSpan(&.{x}),
            .storage = .stack_frame,
            .next = s_ret,
        } });
        _ = try b.addProc(&.{x}, &.{ x, lst }, s_lst, .u64);

        try testing.expectError(error.InvalidStackFrameAlloc, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }
}

test "verifyLowered rejects pass_arena ABI mismatch, remaining RC, heap taint, escape, and use-after-reset" {
    const allocator = testing.allocator;

    // Case A: `pass_arena = true` calling a proc with `takes_caller_arena = false`.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const cx = try b.local(.u64);
        const callee = try b.addProc(&.{cx}, &.{cx}, try b.stmt(.{ .ret = .{ .value = cx } }), .u64);

        const x = try b.local(.u64);
        const r = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = r } });
        const s_exit = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .deinit, .next = s_ret } });
        const s_call = try b.stmt(.{ .assign_call = .{
            .target = r,
            .proc = callee,
            .args = try store.addLocalSpan(&.{x}),
            .extra = try store.addStmtRow(LIR.CallExtra, .{ .pass_arena = true }),
            .next = s_exit,
        } });
        const s_enter = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_call } });
        const caller = try b.addProc(&.{x}, &.{ x, r }, s_enter, .u64);
        store.setProcArenaInfo(caller, .{ .takes_caller_arena = false, .mark_count = 1 });

        try testing.expectError(error.PassArenaAbiMismatch, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // Case B: Remaining `decref` on a promoted `.scoped_arena` allocation (S3 violation).
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const bx = try b.local(box_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_exit = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .deinit, .next = s_ret } });
        const s_dec = try b.stmt(.{ .decref = .{
            .value = bx,
            .rc = try store.addRcHelperRef(.{ .concrete = .{ .op = .decref, .layout_idx = box_u64 } }),
            .next = s_exit,
        } });
        const s_bx = try b.stmt(.{ .assign_low_level = .{
            .target = bx,
            .op = .box_box,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena }),
            .next = s_dec,
        } });
        const s_enter = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_bx } });
        const proc = try b.addProc(&.{x}, &.{ x, bx }, s_enter, .u64);
        store.setProcArenaInfo(proc, .{ .takes_caller_arena = false, .mark_count = 1 });

        try testing.expectError(error.PromotedComponentHasRemainingRc, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // Case C: Promoted `.scoped_arena` allocation mixed with a `.heap` allocation (S4 violation).
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const arena_bx = try b.local(box_u64);
        const heap_bx = try b.local(box_u64);
        const merged = try b.local(box_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_exit = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .deinit, .next = s_ret } });
        const s_m2 = try b.stmt(.{ .set_local = .{ .target = merged, .value = heap_bx, .mode = .replace_existing, .next = s_exit } });
        const s_m1 = try b.stmt(.{ .set_local = .{ .target = merged, .value = arena_bx, .mode = .initialize_join_param, .next = s_m2 } });
        const s_hb = try b.ll(heap_bx, .box_box, &.{x}, s_m1);
        const s_ab = try b.stmt(.{ .assign_low_level = .{
            .target = arena_bx,
            .op = .box_box,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena }),
            .next = s_hb,
        } });
        const s_enter = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_ab } });
        const proc = try b.addProc(&.{x}, &.{ x, arena_bx, heap_bx, merged }, s_enter, .u64);
        store.setProcArenaInfo(proc, .{ .takes_caller_arena = false, .mark_count = 1 });

        try testing.expectError(error.PromotedComponentHeapTainted, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // Case D: `.stack_frame` allocation returned via `ret` (S1 escape violation).
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const bx = try b.local(box_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = bx } });
        const s_bx = try b.stmt(.{ .assign_low_level = .{
            .target = bx,
            .op = .box_box,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .stack_frame }),
            .next = s_ret,
        } });
        _ = try b.addProc(&.{x}, &.{ x, bx }, s_bx, box_u64);

        try testing.expectError(error.PromotedComponentEscapes, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // Case E: `.scoped_arena` allocation read AFTER `arena_exit(.reset)` (S2 use-after-reset violation).
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const bx = try b.local(box_u64);
        const v = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = v } });
        const s_deinit = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .deinit, .next = s_ret } });
        // Illegal read of `bx` AFTER mark 1 was reset!
        const s_use_after = try b.ll(v, .box_unbox_borrowed, &.{bx}, s_deinit);
        const s_reset1 = try b.stmt(.{ .arena_exit = .{ .mark_slot = 1, .depth = 1, .mode = .reset, .next = s_use_after } });
        const s_bx = try b.stmt(.{ .assign_low_level = .{
            .target = bx,
            .op = .box_box,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena }),
            .next = s_reset1,
        } });
        const s_enter1 = try b.stmt(.{ .arena_enter = .{ .mark_slot = 1, .depth = 1, .next = s_bx } });
        const s_enter0 = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_enter1 } });
        const proc = try b.addProc(&.{x}, &.{ x, bx, v }, s_enter0, .u64);
        store.setProcArenaInfo(proc, .{ .takes_caller_arena = false, .mark_count = 2 });

        try testing.expectError(error.PromotedValueLiveAcrossArenaReset, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }
}

test "takes_caller_arena callee with active inner loop_iter_arena and dual arena/heap callers" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);
    const list_u64 = try layouts.insertList(.u64);
    var b: Builder = .{ .store = &store, .layouts = &layouts };

    // Helper: read_list(l: List(U64)) -> U64
    const read_list = blk: {
        const pl = try b.local(list_u64);
        const c0 = try b.local(.u64);
        const n = try b.local(.u64);
        const e0 = try b.local(.u64);
        const out = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = out } });
        const s_add = try b.ll(out, .num_int_add_wrap, &.{ n, e0 }, s_ret);
        const s_get = try b.ll(e0, .list_get_unsafe, &.{ pl, c0 }, s_add);
        const s_len = try b.ll(n, .list_len, &.{pl}, s_get);
        const s_c0 = try b.litU64(c0, 0, s_len);
        break :blk try b.addProc(&.{pl}, &.{ pl, c0, n, e0, out }, s_c0, .u64);
    };

    // Callee `build_with_inner_loop(n: U64) -> Box(U64)`:
    // Loops `k = 0..n`, allocating a loop-local `List(U64)` each iteration (promoted to
    // `loop_iter_arena` at depth 0 inside the `takes_caller_arena` clone!), accumulating
    // into `acc`, then returns `Box.box(acc)` in the caller's arena!
    const build_with_inner_loop = blk: {
        const jid: JoinPointId = @fromBackingInt(1);
        const pn = try b.local(.u64);
        const k = try b.local(.u64);
        const acc = try b.local(.u64);
        const c0 = try b.local(.u64);
        const c1 = try b.local(.u64);
        const cond = try b.local(.bool);
        const k1 = try b.local(.u64);
        const lst = try b.local(list_u64);
        const v = try b.local(.u64);
        const na = try b.local(.u64);
        const bx = try b.local(box_u64);

        const s_ret = try b.stmt(.{ .ret = .{ .value = bx } });
        const s_mk_bx = try b.ll(bx, .box_box, &.{acc}, s_ret);

        const s_back = try b.stmt(.{ .jump = .{ .target = jid } });
        const s_set_k = try b.stmt(.{ .set_local = .{ .target = k, .value = k1, .mode = .initialize_join_param, .next = s_back } });
        const s_set_a = try b.stmt(.{ .set_local = .{ .target = acc, .value = na, .mode = .initialize_join_param, .next = s_set_k } });
        const s_na = try b.ll(na, .num_int_add_wrap, &.{ acc, v }, s_set_a);
        const s_rd = try b.stmt(.{ .assign_call = .{ .target = v, .proc = read_list, .args = try store.addLocalSpan(&.{lst}), .next = s_na } });
        const s_lst = try b.stmt(.{ .assign_list = .{ .target = lst, .elems = try store.addLocalSpan(&.{ k, acc }), .next = s_rd } });
        const s_k1 = try b.ll(k1, .num_int_add_wrap, &.{ k, c1 }, s_lst);

        const s_sw = try b.stmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_k1 }}),
            .default_branch = s_mk_bx,
        } });
        const s_cmp = try b.ll(cond, .num_is_lt, &.{ k, pn }, s_sw);
        const s_enter = try b.stmt(.{ .jump = .{ .target = jid } });
        const s_init_a = try b.stmt(.{ .set_local = .{ .target = acc, .value = c0, .mode = .initialize_join_param, .next = s_enter } });
        const s_init_k = try b.stmt(.{ .set_local = .{ .target = k, .value = c0, .mode = .initialize_join_param, .next = s_init_a } });
        const s_join = try b.stmt(.{ .join = .{
            .id = jid,
            .params = try store.addLocalSpan(&.{ k, acc }),
            .body = s_cmp,
            .remainder = s_init_k,
        } });
        const s_c1 = try b.litU64(c1, 1, s_join);
        const s_c0 = try b.litU64(c0, 0, s_c1);
        break :blk try b.addProc(&.{pn}, &.{ pn, k, acc, c0, c1, cond, k1, lst, v, na, bx }, s_c0, box_u64);
    };

    // Escaping caller `escape_caller(n: U64) -> Box(U64)` (keeps original heap callee!).
    const escape_caller = blk: {
        const pn = try b.local(.u64);
        const bx = try b.local(box_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = bx } });
        const s_call = try b.stmt(.{ .assign_call = .{
            .target = bx,
            .proc = build_with_inner_loop,
            .args = try store.addLocalSpan(&.{pn}),
            .next = s_ret,
        } });
        break :blk try b.addProc(&.{pn}, &.{ pn, bx }, s_call, box_u64);
    };

    // Promoted caller `arena_caller(n: U64) -> U64` (calls `build_with_inner_loop__arena` via
    // `pass_arena = true` AND calls `escape_caller` on heap, proving dual callers coexist!).
    const arena_caller = blk: {
        const pn = try b.local(.u64);
        const b1 = try b.local(box_u64);
        const b2 = try b.local(box_u64);
        const v1 = try b.local(.u64);
        const v2 = try b.local(.u64);
        const out = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = out } });
        const s_add = try b.ll(out, .num_int_add_wrap, &.{ v1, v2 }, s_ret);
        const s_u2 = try b.ll(v2, .box_unbox_borrowed, &.{b2}, s_add);
        const s_u1 = try b.ll(v1, .box_unbox_borrowed, &.{b1}, s_u2);
        const s_c2 = try b.stmt(.{ .assign_call = .{ .target = b2, .proc = escape_caller, .args = try store.addLocalSpan(&.{pn}), .next = s_u1 } });
        const s_c1 = try b.stmt(.{ .assign_call = .{ .target = b1, .proc = build_with_inner_loop, .args = try store.addLocalSpan(&.{pn}), .next = s_c2 } });
        break :blk try b.addProc(&.{pn}, &.{ pn, b1, b2, v1, v2, out }, s_c1, .u64);
    };

    // Stamp a site `code_key` to verify clones derive a fresh `code_key` (P1-NEW-1).
    const src_code_key: [32]u8 = @splat(0x42);
    store.getProcSpecPtr(build_with_inner_loop).code_key = src_code_key;

    _ = try Arc.insert(&store, &layouts, .{});

    // Baseline VM before lowering.
    var vm_before = ArenaLirVm.init(allocator, &store, &layouts);
    defer vm_before.deinit();
    const before_stats = try vm_before.runRootU64(arena_caller, &.{5});

    // Lower + independently certify!
    const stats = try ArenaLower.run(allocator, &store, &layouts);
    try ArenaLower.verifyLowered(allocator, &store, &layouts);

    try testing.expect(stats.callee_arena_clones >= 1);
    try testing.expect(stats.pass_arena_calls >= 1);
    try testing.expect(stats.loop_arena_allocs >= 1);

    // Verify the specialized `takes_caller_arena` clone has `mark_count >= 1`, populated
    // `join_points` (P0-NEW-2), and a freshly derived `code_key` (P1-NEW-1)!
    var saw_callee_with_inner_mark = false;
    for (0..store.procSpecCount()) |pi| {
        const pid: LirProcSpecId = @fromBackingInt(@intCast(pi));
        const ai = store.procArenaInfo(pid);
        if (ai.takes_caller_arena and ai.mark_count >= 1) {
            const clone_spec = store.getProcSpec(pid);
            try testing.expectEqual(@as(u32, 1), clone_spec.join_points.len);
            try testing.expect(clone_spec.code_key != null);
            try testing.expect(!std.mem.eql(u8, &clone_spec.code_key.?, &src_code_key));
            saw_callee_with_inner_mark = true;
        }
    }
    try testing.expect(saw_callee_with_inner_mark);

    // Lowered VM: bit-exact result, 0 leaks, and real `ScopedArena` marks pushed/popped inside callee!
    var vm_after = ArenaLirVm.init(allocator, &store, &layouts);
    defer vm_after.deinit();
    const after_stats = try vm_after.runRootU64(arena_caller, &.{5});
    try testing.expectEqual(before_stats.result, after_stats.result);
    try testing.expect(after_stats.arena_allocs > 0);
}

test "ArenaLower and verifyLowered agree on ZST box alongside non-ZST box" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);
    const box_zst = try layouts.insertBox(.zst);
    const pair_t = try layouts.putNominalStructFields(&.{
        .{ .index = 0, .layout = box_u64 },
        .{ .index = 1, .layout = box_zst },
    });
    var b: Builder = .{ .store = &store, .layouts = &layouts };

    const x = try b.local(.u64);
    const z = try b.local(.zst);
    const bx_u = try b.local(box_u64);
    const bx_z = try b.local(box_zst);
    const pr = try b.local(pair_t);
    const f0 = try b.local(box_u64);
    const v = try b.local(.u64);

    const s_ret = try b.stmt(.{ .ret = .{ .value = v } });
    const s_ub = try b.ll(v, .box_unbox_borrowed, &.{f0}, s_ret);
    const s_f0 = try b.stmt(.{ .assign_ref = .{ .target = f0, .op = .field(pr, 0), .next = s_ub } });
    const s_pr = try b.stmt(.{ .assign_struct = .{ .target = pr, .fields = try store.addLocalSpan(&.{ bx_u, bx_z }), .next = s_f0 } });
    const s_bz = try b.ll(bx_z, .box_box, &.{z}, s_pr);
    const s_bu = try b.ll(bx_u, .box_box, &.{x}, s_bz);
    const s_z = try b.stmt(.{ .init_uninitialized = .{ .target = z, .next = s_bu } });
    _ = try b.addProc(&.{x}, &.{ x, z, bx_u, bx_z, pr, f0, v }, s_z, .u64);

    _ = try Arc.insert(&store, &layouts, .{});

    _ = try ArenaLower.run(allocator, &store, &layouts);
    try ArenaLower.verifyLowered(allocator, &store, &layouts);
}

test "verifyLowered rejects non-analyzable mutations, caller-arena escapes, invalid metadata, mark errors, cycle reentry, and P0-3/P0-4 bypasses" {
    const allocator = testing.allocator;

    // Case 1: Non-analyzable `.dyn` proc mutated with `.scoped_arena` (also tests P1-2 errdefer safety!).
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const bx = try b.local(box_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_bx = try b.stmt(.{ .assign_low_level = .{
            .target = bx,
            .op = .box_box,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena }),
            .next = s_ret,
        } });
        const s_dyn = try b.stmt(.{ .dyn = .{
            .target = null,
            .data = try store.addStmtRow(LIR.DynOp, .{ .frame_alloc = {} }),
            .next = s_bx,
        } });
        _ = try b.addProc(&.{x}, &.{ x, bx }, s_dyn, .u64);

        try testing.expectError(error.NonAnalyzableProcMutated, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // Case 2: Non-analyzable header (`may_leave_pending = true`) mutated with `.scoped_arena`.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const bx = try b.local(box_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_bx = try b.stmt(.{ .assign_low_level = .{
            .target = bx,
            .op = .box_box,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena }),
            .next = s_ret,
        } });
        const pid = try b.addProc(&.{x}, &.{ x, bx }, s_bx, .u64);
        store.getProcSpecPtr(pid).may_leave_pending = true;

        try testing.expectError(error.NonAnalyzableProcMutated, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // Case 3: `takes_caller_arena` proc escaped via `proc_ref`, `assign_packed_erased_fn`, and `dyn(.closure)`.
    inline for (0..3) |escape_kind| {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const cx = try b.local(.u64);
        const arena_proc = try b.addProc(&.{cx}, &.{cx}, try b.stmt(.{ .ret = .{ .value = cx } }), .u64);
        store.setProcArenaInfo(arena_proc, .{ .takes_caller_arena = true, .mark_count = 0 });

        const x = try b.local(.u64);
        const fn_local = try b.local(.opaque_ptr);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_escape = switch (escape_kind) {
            0 => try b.stmt(.{ .assign_literal = .{ .target = fn_local, .value = .{ .proc_ref = arena_proc }, .next = s_ret } }),
            1 => try b.stmt(.{ .assign_packed_erased_fn = .{
                .target = fn_local,
                .data = try store.addStmtRow(LIR.PackedErasedFnData, .{
                    .proc = arena_proc,
                    .capture = .none,
                    .capture_layout = .none,
                    .on_drop = .none,
                }),
                .next = s_ret,
            } }),
            2 => try b.stmt(.{ .dyn = .{
                .target = fn_local,
                .data = try store.addStmtRow(LIR.DynOp, .{ .closure = .{ .proc = arena_proc, .capture = x } }),
                .next = s_ret,
            } }),
            else => unreachable, // inline for (0..3)
        };
        _ = try b.addProc(&.{x}, &.{ x, fn_local }, s_escape, .u64);

        try testing.expectError(error.CallerArenaProcEscapedAsValue, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // Case 4: `InvalidArenaMetadata`: non-alloc op stamped `.scoped_arena`, empty `assign_list`,
    // `dyn_elem_desc = true`, and exported `takes_caller_arena` proc.
    {
        // 4a: non-alloc op stamped `.scoped_arena`
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const y = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = y } });
        const s_exit = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .deinit, .next = s_ret } });
        const s_add = try b.stmt(.{ .assign_low_level = .{
            .target = y,
            .op = .num_int_add_wrap,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.num_int_add_wrap.rcEffect()),
            .args = try store.addLocalSpan(&.{ x, x }),
            .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena }),
            .next = s_exit,
        } });
        const s_enter = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_add } });
        const pid = try b.addProc(&.{x}, &.{ x, y }, s_enter, .u64);
        store.setProcArenaInfo(pid, .{ .takes_caller_arena = false, .mark_count = 1 });
        try testing.expectError(error.InvalidArenaMetadata, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }
    {
        // 4b: empty `assign_list` stamped `.scoped_arena`
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const list_u64 = try layouts.insertList(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const lst = try b.local(list_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_exit = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .deinit, .next = s_ret } });
        const s_lst = try b.stmt(.{ .assign_list = .{ .target = lst, .elems = LIR.LocalSpan.empty(), .storage = .scoped_arena, .next = s_exit } });
        const s_enter = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_lst } });
        const pid = try b.addProc(&.{x}, &.{ x, lst }, s_enter, .u64);
        store.setProcArenaInfo(pid, .{ .takes_caller_arena = false, .mark_count = 1 });
        try testing.expectError(error.InvalidArenaMetadata, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }
    {
        // 4c: `dyn_elem_desc = true` stamped `.scoped_arena`
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const list_u64 = try layouts.insertList(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const lst = try b.local(list_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_exit = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .deinit, .next = s_ret } });
        const s_lst = try b.stmt(.{ .assign_low_level = .{
            .target = lst,
            .op = .list_with_capacity,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.list_with_capacity.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena, .dyn_elem_desc = true }),
            .next = s_exit,
        } });
        const s_enter = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_lst } });
        const pid = try b.addProc(&.{x}, &.{ x, lst }, s_enter, .u64);
        store.setProcArenaInfo(pid, .{ .takes_caller_arena = false, .mark_count = 1 });
        try testing.expectError(error.InvalidArenaMetadata, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }
    {
        // 4d: exported proc with `takes_caller_arena = true`
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const pid = try b.addProc(&.{x}, &.{x}, try b.stmt(.{ .ret = .{ .value = x } }), .u64);
        store.getProcSpecPtr(pid).exported = true;
        store.setProcArenaInfo(pid, .{ .takes_caller_arena = true, .mark_count = 0 });
        try testing.expectError(error.InvalidArenaMetadata, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // Case 5: `DuplicateActiveMarkSlot`, `MarkSlotOutOfBounds`, `InvalidArenaDepth`.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_e1 = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 1, .next = s_ret } });
        const s_e0 = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_e1 } });
        const pid = try b.addProc(&.{x}, &.{x}, s_e0, .u64);
        store.setProcArenaInfo(pid, .{ .takes_caller_arena = false, .mark_count = 2 });
        try testing.expectError(error.DuplicateActiveMarkSlot, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_e0 = try b.stmt(.{ .arena_enter = .{ .mark_slot = 1, .depth = 0, .next = s_ret } });
        const pid = try b.addProc(&.{x}, &.{x}, s_e0, .u64);
        store.setProcArenaInfo(pid, .{ .takes_caller_arena = false, .mark_count = 1 });
        try testing.expectError(error.MarkSlotOutOfBounds, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_e0 = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 1, .next = s_ret } });
        const pid = try b.addProc(&.{x}, &.{x}, s_e0, .u64);
        store.setProcArenaInfo(pid, .{ .takes_caller_arena = false, .mark_count = 1 });
        try testing.expectError(error.InvalidArenaDepth, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // Case 6: `.stack_frame` cycle-reentry live alias (`PromotedValueLiveAcrossArenaReset`).
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const jid: JoinPointId = @fromBackingInt(1);
        const x = try b.local(.u64);
        const prev = try b.local(box_u64);
        const curr = try b.local(box_u64);
        const v = try b.local(.u64);

        const s_ret = try b.stmt(.{ .ret = .{ .value = v } });
        const s_read_prev = try b.ll(v, .box_unbox_borrowed, &.{prev}, s_ret);
        const s_back = try b.stmt(.{ .jump = .{ .target = jid } });
        const s_set_prev = try b.stmt(.{ .set_local = .{ .target = prev, .value = curr, .mode = .initialize_join_param, .next = s_back } });
        const s_sw = try b.stmt(.{ .switch_stmt = .{
            .cond = x,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_set_prev }}),
            .default_branch = s_read_prev,
        } });
        // `.stack_frame` alloc on a cycle while `prev` (in the same component!) is live-in here!
        const s_alloc = try b.stmt(.{ .assign_low_level = .{
            .target = curr,
            .op = .box_box,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .stack_frame }),
            .next = s_sw,
        } });
        const s_enter = try b.stmt(.{ .jump = .{ .target = jid } });
        const s_init = try b.stmt(.{ .init_uninitialized = .{ .target = prev, .next = s_enter } });
        const s_join = try b.stmt(.{ .join = .{
            .id = jid,
            .params = try store.addLocalSpan(&.{prev}),
            .body = s_alloc,
            .remainder = s_init,
        } });
        _ = try b.addProc(&.{x}, &.{ x, prev, curr, v }, s_join, .u64);

        try testing.expectError(error.PromotedValueLiveAcrossArenaReset, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // Case 7 (P0-3): Evil `takes_caller_arena` proc returning a `.heap` box (even with 0 promoted sites!).
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const cx = try b.local(.u64);
        const hbx = try b.local(box_u64);
        const evil_callee = try b.addProc(&.{cx}, &.{ cx, hbx }, try b.ll(hbx, .box_box, &.{cx}, try b.stmt(.{ .ret = .{ .value = hbx } })), box_u64);
        store.setProcArenaInfo(evil_callee, .{ .takes_caller_arena = true, .mark_count = 0 });

        const x = try b.local(.u64);
        const r = try b.local(box_u64);
        const v = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = v } });
        const s_exit = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .deinit, .next = s_ret } });
        const s_ub = try b.ll(v, .box_unbox_borrowed, &.{r}, s_exit);
        const s_call = try b.stmt(.{ .assign_call = .{
            .target = r,
            .proc = evil_callee,
            .args = try store.addLocalSpan(&.{x}),
            .extra = try store.addStmtRow(LIR.CallExtra, .{ .pass_arena = true }),
            .next = s_ub,
        } });
        const s_enter = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_call } });
        const caller = try b.addProc(&.{x}, &.{ x, r, v }, s_enter, .u64);
        store.setProcArenaInfo(caller, .{ .takes_caller_arena = false, .mark_count = 1 });

        try testing.expectError(error.PromotedComponentHeapTainted, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // Case 8 (P0-4): Read-only 2-param callee merging both params via `set_local`, called with
    // one `.scoped_arena` box and one `.heap` box -> S4 heap mixing rejected!
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        // `pick(a: Box(U64), b: Box(U64)) -> U64`: merges `a` and `b` into `chosen`, unboxes it.
        const pick = blk: {
            const pa = try b.local(box_u64);
            const pb = try b.local(box_u64);
            const chosen = try b.local(box_u64);
            const v = try b.local(.u64);
            const s_ret = try b.stmt(.{ .ret = .{ .value = v } });
            const s_ub = try b.ll(v, .box_unbox_borrowed, &.{chosen}, s_ret);
            const s_sb = try b.stmt(.{ .set_local = .{ .target = chosen, .value = pb, .mode = .replace_existing, .next = s_ub } });
            const s_sa = try b.stmt(.{ .set_local = .{ .target = chosen, .value = pa, .mode = .initialize_join_param, .next = s_sb } });
            break :blk try b.addProc(&.{ pa, pb }, &.{ pa, pb, chosen, v }, s_sa, .u64);
        };

        const x = try b.local(.u64);
        const abx = try b.local(box_u64);
        const hbx = try b.local(box_u64);
        const v = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = v } });
        const s_exit = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .deinit, .next = s_ret } });
        const s_call = try b.stmt(.{ .assign_call = .{
            .target = v,
            .proc = pick,
            .args = try store.addLocalSpan(&.{ abx, hbx }),
            .next = s_exit,
        } });
        const s_hb = try b.ll(hbx, .box_box, &.{x}, s_call);
        const s_ab = try b.stmt(.{ .assign_low_level = .{
            .target = abx,
            .op = .box_box,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena }),
            .next = s_hb,
        } });
        const s_enter = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_ab } });
        const caller = try b.addProc(&.{x}, &.{ x, abx, hbx, v }, s_enter, .u64);
        store.setProcArenaInfo(caller, .{ .takes_caller_arena = false, .mark_count = 1 });

        try testing.expectError(error.PromotedComponentHeapTainted, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // Case 9 (P2-NEW-1): `Layout.box(.zst)` (`insertBox(.zst)`) stamped `.stack_frame` or `.scoped_arena`.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_zst = try layouts.insertBox(.zst);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const z = try b.local(.zst);
        const bx = try b.local(box_zst);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_bx = try b.stmt(.{ .assign_low_level = .{
            .target = bx,
            .op = .box_box,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
            .args = try store.addLocalSpan(&.{z}),
            .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .stack_frame }),
            .next = s_ret,
        } });
        const s_z = try b.stmt(.{ .init_uninitialized = .{ .target = z, .next = s_bx } });
        _ = try b.addProc(&.{x}, &.{ x, z, bx }, s_z, .u64);

        try testing.expectError(error.InvalidStackFrameAlloc, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // Case 10 (P0-NEW-2): Stale `LirProcSpec.join_points` body pointer out of sync with `CFStmt.join.body`.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const jid: JoinPointId = @fromBackingInt(1);
        const x = try b.local(.u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_jump = try b.stmt(.{ .jump = .{ .target = jid } });
        const s_join = try b.stmt(.{ .join = .{
            .id = jid,
            .params = LIR.LocalSpan.empty(),
            .body = s_ret,
            .remainder = s_jump,
        } });
        const pid = try b.addProc(&.{x}, &.{x}, s_join, .u64);
        // Point `join_points[0].body` at `s_join` instead of `s_ret`.
        store.getProcSpecPtr(pid).join_points = try store.addJoinPointSpan(&.{.{
            .id = jid,
            .params = LIR.LocalSpan.empty(),
            .body = s_join,
        }});

        try testing.expectError(error.InvalidArenaMetadata, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }
}

test "nested Box(Box(U64)) and paired {Box, Box} inside a loop promote to stack_frame and pass verifyLowered (P0-NEW-1)" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);
    const box_box_u64 = try layouts.insertBox(box_u64);
    const pair_boxes = try layouts.putNominalStructFields(&.{
        .{ .index = 0, .layout = box_u64 },
        .{ .index = 1, .layout = box_u64 },
    });
    var b: Builder = .{ .store = &store, .layouts = &layouts };

    const jid: JoinPointId = @fromBackingInt(1);
    const pn = try b.local(.u64);
    const k = try b.local(.u64);
    const acc = try b.local(.u64);
    const c0 = try b.local(.u64);
    const c1 = try b.local(.u64);
    const cond = try b.local(.bool);
    const k1 = try b.local(.u64);

    // Nested `Box(Box(U64))`
    const a = try b.local(box_u64);
    const bb = try b.local(box_box_u64);
    const un_bb = try b.local(box_u64);
    const v_nested = try b.local(.u64);

    // Paired `{ Box(U64), Box(U64) }`
    const p0 = try b.local(box_u64);
    const p1 = try b.local(box_u64);
    const pr = try b.local(pair_boxes);
    const f0 = try b.local(box_u64);
    const f1 = try b.local(box_u64);
    const v0 = try b.local(.u64);
    const v1 = try b.local(.u64);
    const s1 = try b.local(.u64);
    const s2 = try b.local(.u64);
    const na = try b.local(.u64);

    const s_ret = try b.stmt(.{ .ret = .{ .value = acc } });
    const s_back = try b.stmt(.{ .jump = .{ .target = jid } });
    const s_set_k = try b.stmt(.{ .set_local = .{ .target = k, .value = k1, .mode = .initialize_join_param, .next = s_back } });
    const s_set_a = try b.stmt(.{ .set_local = .{ .target = acc, .value = na, .mode = .initialize_join_param, .next = s_set_k } });
    const s_na = try b.ll(na, .num_int_add_wrap, &.{ acc, s2 }, s_set_a);
    const s_s2 = try b.ll(s2, .num_int_add_wrap, &.{ s1, v_nested }, s_na);
    const s_s1 = try b.ll(s1, .num_int_add_wrap, &.{ v0, v1 }, s_s2);
    const s_v1 = try b.ll(v1, .box_unbox_borrowed, &.{f1}, s_s1);
    const s_v0 = try b.ll(v0, .box_unbox_borrowed, &.{f0}, s_v1);
    const s_f1 = try b.stmt(.{ .assign_ref = .{ .target = f1, .op = .field(pr, 1), .next = s_v0 } });
    const s_f0 = try b.stmt(.{ .assign_ref = .{ .target = f0, .op = .field(pr, 0), .next = s_f1 } });
    const s_pr = try b.stmt(.{ .assign_struct = .{ .target = pr, .fields = try store.addLocalSpan(&.{ p0, p1 }), .next = s_f0 } });
    const s_p1 = try b.ll(p1, .box_box, &.{k1}, s_pr);
    const s_p0 = try b.ll(p0, .box_box, &.{k}, s_p1);

    const s_vn = try b.ll(v_nested, .box_unbox_borrowed, &.{un_bb}, s_p0);
    const s_unbb = try b.ll(un_bb, .box_unbox_borrowed, &.{bb}, s_vn);
    const s_bb = try b.ll(bb, .box_box, &.{a}, s_unbb);
    const s_a = try b.ll(a, .box_box, &.{k}, s_bb);
    const s_k1 = try b.ll(k1, .num_int_add_wrap, &.{ k, c1 }, s_a);

    const s_sw = try b.stmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_k1 }}),
        .default_branch = s_ret,
    } });
    const s_cmp = try b.ll(cond, .num_is_lt, &.{ k, pn }, s_sw);
    const s_enter = try b.stmt(.{ .jump = .{ .target = jid } });
    const s_init_a = try b.stmt(.{ .set_local = .{ .target = acc, .value = c0, .mode = .initialize_join_param, .next = s_enter } });
    const s_init_k = try b.stmt(.{ .set_local = .{ .target = k, .value = c0, .mode = .initialize_join_param, .next = s_init_a } });
    const s_join = try b.stmt(.{ .join = .{
        .id = jid,
        .params = try store.addLocalSpan(&.{ k, acc }),
        .body = s_cmp,
        .remainder = s_init_k,
    } });
    const s_c1 = try b.litU64(c1, 1, s_join);
    const s_c0 = try b.litU64(c0, 0, s_c1);
    const root = try b.addProc(
        &.{pn},
        &.{ pn, k, acc, c0, c1, cond, k1, a, bb, un_bb, v_nested, p0, p1, pr, f0, f1, v0, v1, s1, s2, na },
        s_c0,
        .u64,
    );

    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{root} });

    var vm_before = ArenaLirVm.init(allocator, &store, &layouts);
    defer vm_before.deinit();
    const before_stats = try vm_before.runRootU64(root, &.{6});

    const stats = try ArenaLower.run(allocator, &store, &layouts);
    try ArenaLower.verifyLowered(allocator, &store, &layouts);

    // All 4 loop-local boxes (`a`, `bb`, `p0`, `p1`) promote to `.stack_frame`!
    try testing.expectEqual(@as(u32, 4), stats.stack_promoted_allocs);

    var vm_after = ArenaLirVm.init(allocator, &store, &layouts);
    defer vm_after.deinit();
    const after_stats = try vm_after.runRootU64(root, &.{6});
    try testing.expectEqual(before_stats.result, after_stats.result);
    try testing.expectEqual(@as(usize, 0), after_stats.heap_allocs);
    try testing.expectEqual(@as(usize, 0), after_stats.rc_ops);
}

test "Stage 1B.4: TRMC returning-loop builder, immortal static_data, and read-only RC-elided callee" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);
    const ptr_box_u64 = try layouts.insertPtr(box_u64);
    const pair_box_u64 = try layouts.putNominalStructFields(&.{
        .{ .index = 0, .layout = .u64 },
        .{ .index = 1, .layout = box_u64 },
    });
    const box_pair = try layouts.insertBox(pair_box_u64);
    const ptr_box_pair = try layouts.insertPtr(box_pair);
    var b: Builder = .{ .store = &store, .layouts = &layouts };

    // 1. Read-only `read_node(node: Box({U64, Box(U64)})) -> U64` with explicit ARC
    // `incref`/`decref` on both `node` and its unboxed child box.
    const read_node = blk: {
        const p_node = try b.local(box_pair);
        const un_pair = try b.local(pair_box_u64);
        const f_val = try b.local(.u64);
        const f_child = try b.local(box_u64);
        const child_val = try b.local(.u64);
        const total = try b.local(.u64);

        const s_ret = try b.stmt(.{ .ret = .{ .value = total } });
        const s_dec_node = try b.stmt(.{ .decref = .{ .value = p_node, .rc = .{ .concrete = .{ .op = .decref, .layout_idx = box_pair } }, .next = s_ret } });
        const s_dec_child = try b.stmt(.{ .decref = .{ .value = f_child, .rc = .{ .concrete = .{ .op = .decref, .layout_idx = box_u64 } }, .next = s_dec_node } });
        const s_sum = try b.ll(total, .num_int_add_wrap, &.{ f_val, child_val }, s_dec_child);
        const s_un_child = try b.ll(child_val, .box_unbox_borrowed, &.{f_child}, s_sum);
        const s_inc_child = try b.stmt(.{ .incref = .{ .value = f_child, .rc = .{ .concrete = .{ .op = .incref, .layout_idx = box_u64 } }, .count = 1, .next = s_un_child } });
        const s_fc = try b.stmt(.{ .assign_ref = .{ .target = f_child, .op = .field(un_pair, 1), .next = s_inc_child } });
        const s_fv = try b.stmt(.{ .assign_ref = .{ .target = f_val, .op = .field(un_pair, 0), .next = s_fc } });
        const s_un = try b.ll(un_pair, .box_unbox_borrowed, &.{p_node}, s_fv);
        const s_inc_node = try b.stmt(.{ .incref = .{ .value = p_node, .rc = .{ .concrete = .{ .op = .incref, .layout_idx = box_pair } }, .count = 1, .next = s_un } });
        break :blk try b.addProc(
            &.{p_node},
            &.{ p_node, un_pair, f_val, f_child, child_val, total },
            s_inc_node,
            .u64,
        );
    };

    // 2. TRMC-shaped returning-loop builder `make_node(n: U64) -> Box({U64, Box(U64)})`
    // using `ptr_alloca`, `box_alloc_zeroed`, `ptr_cast`, `ptr_store`, `ptr_load`,
    // and an immortal `.static_data` base case.
    const make_node = blk: {
        const jid: JoinPointId = @fromBackingInt(1);
        const pn = try b.local(.u64);
        const k = try b.local(.u64);
        const c0 = try b.local(.u64);
        const c1 = try b.local(.u64);
        const cond = try b.local(.bool);
        const k1 = try b.local(.u64);
        const head = try b.local(ptr_box_pair);
        const hole = try b.local(ptr_box_pair);
        const cell = try b.local(box_pair);
        const next_hole = try b.local(ptr_box_pair);
        const leaf = try b.local(box_pair);
        const final = try b.local(box_pair);
        const st1 = try b.local(.zst);
        const st2 = try b.local(.zst);

        const s_ret = try b.stmt(.{ .ret = .{ .value = final } });
        const s_load = try b.ll(final, .ptr_load, &.{head}, s_ret);
        const s_store_leaf = try b.ll(st2, .ptr_store, &.{ hole, leaf }, s_load);
        const s_leaf = try b.stmt(.{ .assign_literal = .{
            .target = leaf,
            .value = .{ .static_data = .{ .id = @fromBackingInt(1) } },
            .next = s_store_leaf,
        } });

        const s_back = try b.stmt(.{ .jump = .{ .target = jid } });
        const s_set_hole = try b.stmt(.{ .set_local = .{ .target = hole, .value = next_hole, .mode = .initialize_join_param, .next = s_back } });
        const s_set_k = try b.stmt(.{ .set_local = .{ .target = k, .value = k1, .mode = .initialize_join_param, .next = s_set_hole } });
        const s_store_node = try b.ll(st1, .ptr_store, &.{ hole, cell }, s_set_k);
        const s_cast = try b.ll(next_hole, .ptr_cast, &.{cell}, s_store_node);
        const s_cell = try b.ll(cell, .box_alloc_zeroed, &.{}, s_cast);
        const s_k1 = try b.ll(k1, .num_int_add_wrap, &.{ k, c1 }, s_cell);

        const s_sw = try b.stmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_k1 }}),
            .default_branch = s_leaf,
        } });
        const s_cmp = try b.ll(cond, .num_is_lt, &.{ k, pn }, s_sw);
        const s_enter = try b.stmt(.{ .jump = .{ .target = jid } });
        const s_init_hole = try b.stmt(.{ .set_local = .{ .target = hole, .value = head, .mode = .initialize_join_param, .next = s_enter } });
        const s_init_k = try b.stmt(.{ .set_local = .{ .target = k, .value = c0, .mode = .initialize_join_param, .next = s_init_hole } });
        const s_alloca = try b.ll(head, .ptr_alloca, &.{}, s_init_k);
        const s_join = try b.stmt(.{ .join = .{
            .id = jid,
            .params = try store.addLocalSpan(&.{ k, hole }),
            .body = s_cmp,
            .remainder = s_alloca,
        } });
        const s_c1 = try b.litU64(c1, 1, s_join);
        const s_c0 = try b.litU64(c0, 0, s_c1);
        break :blk try b.addProc(
            &.{pn},
            &.{ pn, k, c0, c1, cond, k1, head, hole, cell, next_hole, leaf, final, st1, st2 },
            s_c0,
            box_pair,
        );
    };

    // 3. Driver loop `run(iters, n)`: calls `node = make_node(n)` + `read_node(node)` per iter.
    const root = blk: {
        const jid: JoinPointId = @fromBackingInt(2);
        const p_iters = try b.local(.u64);
        const p_n = try b.local(.u64);
        const i = try b.local(.u64);
        const acc = try b.local(.u64);
        const c0 = try b.local(.u64);
        const c1 = try b.local(.u64);
        const cond = try b.local(.bool);
        const next_i = try b.local(.u64);
        const node = try b.local(box_pair);
        const val = try b.local(.u64);
        const acc1 = try b.local(.u64);

        const s_ret = try b.stmt(.{ .ret = .{ .value = acc } });
        const s_back = try b.stmt(.{ .jump = .{ .target = jid } });
        const s_set_i = try b.stmt(.{ .set_local = .{ .target = i, .value = next_i, .mode = .initialize_join_param, .next = s_back } });
        const s_set_acc = try b.stmt(.{ .set_local = .{ .target = acc, .value = acc1, .mode = .initialize_join_param, .next = s_set_i } });
        const s_dec = try b.stmt(.{ .decref = .{ .value = node, .rc = .{ .concrete = .{ .op = .decref, .layout_idx = box_pair } }, .next = s_set_acc } });
        const s_add = try b.ll(acc1, .num_int_add_wrap, &.{ acc, val }, s_dec);
        const s_read = try b.stmt(.{ .assign_call = .{
            .target = val,
            .proc = read_node,
            .args = try store.addLocalSpan(&.{node}),
            .next = s_add,
        } });
        const s_make = try b.stmt(.{ .assign_call = .{
            .target = node,
            .proc = make_node,
            .args = try store.addLocalSpan(&.{p_n}),
            .next = s_read,
        } });
        const s_next_i = try b.ll(next_i, .num_int_add_wrap, &.{ i, c1 }, s_make);
        const s_sw = try b.stmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_next_i }}),
            .default_branch = s_ret,
        } });
        const s_cmp = try b.ll(cond, .num_is_lt, &.{ i, p_iters }, s_sw);
        const s_enter = try b.stmt(.{ .jump = .{ .target = jid } });
        const s_init_acc = try b.stmt(.{ .set_local = .{ .target = acc, .value = c0, .mode = .initialize_join_param, .next = s_enter } });
        const s_init_i = try b.stmt(.{ .set_local = .{ .target = i, .value = c0, .mode = .initialize_join_param, .next = s_init_acc } });
        const s_join = try b.stmt(.{ .join = .{
            .id = jid,
            .params = try store.addLocalSpan(&.{ i, acc }),
            .body = s_cmp,
            .remainder = s_init_i,
        } });
        const s_c1 = try b.litU64(c1, 1, s_join);
        const s_c0 = try b.litU64(c0, 0, s_c1);
        break :blk try b.addProc(
            &.{ p_iters, p_n },
            &.{ p_iters, p_n, i, acc, c0, c1, cond, next_i, node, val, acc1 },
            s_c0,
            .u64,
        );
    };
    _ = ptr_box_u64;

    const orig_procs = store.procSpecCount();
    const stats = try ArenaLower.run(allocator, &store, &layouts);
    try ArenaLower.verifyLowered(allocator, &store, &layouts);

    // Both `make_node` (caller-arena clone) and `read_node` (read-only RC-elided clone)
    // must be specialized, and `root` must pass its loop-scoped arena to `make_node`.
    try testing.expectEqual(@as(u32, 2), stats.callee_arena_clones);
    try testing.expect(stats.pass_arena_calls >= 1);
    try testing.expect(stats.arena_enter_stmts >= 2);
    try testing.expect(stats.elided_rc_stmts >= 5);

    var saw_caller_arena_clone = false;
    var saw_readonly_clone = false;
    for (orig_procs..store.procSpecCount()) |pi| {
        const pid: LirProcSpecId = @fromBackingInt(@intCast(pi));
        const info = store.procArenaInfo(pid);
        if (info.takes_caller_arena) {
            saw_caller_arena_clone = true;
            try testing.expectEqual(@as(u16, 0), info.mark_count);
        } else {
            saw_readonly_clone = true;
            try testing.expectEqual(@as(u16, 0), info.mark_count);
            // Verify ZERO RC statements survive in the read-only clone.
            const BodyClone = @import("body_clone.zig");
            var walk = try BodyClone.ReachableStmts.initWithAllocator(&store, store.getProcSpec(pid).body.get().?, allocator);
            defer walk.deinit();
            while (try walk.next()) |sid| {
                switch (store.getCFStmt(sid)) {
                    .incref, .decref, .decref_if_initialized, .free => return error.TestUnexpectedResult,
                    .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .arena_enter, .arena_exit, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash, .dyn => {},
                }
            }
        }
    }
    try testing.expect(saw_caller_arena_clone);
    try testing.expect(saw_readonly_clone);
    try testing.expect(store.procArenaInfo(root).mark_count >= 2);
}

test "Stage 1B.4: multi-param read-only callee specialization with mixed (arena, heap) and (arena, arena) calls" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);
    var b: Builder = .{ .store = &store, .layouts = &layouts };

    // `read_pair(a: Box(U64), b: Box(U64)) -> U64`: independent read-only params, both with RC.
    const read_pair = blk: {
        const pa = try b.local(box_u64);
        const pb = try b.local(box_u64);
        const va = try b.local(.u64);
        const vb = try b.local(.u64);
        const sum = try b.local(.u64);

        const s_ret = try b.stmt(.{ .ret = .{ .value = sum } });
        const s_dec_b = try b.stmt(.{ .decref = .{ .value = pb, .rc = .{ .concrete = .{ .op = .decref, .layout_idx = box_u64 } }, .next = s_ret } });
        const s_dec_a = try b.stmt(.{ .decref = .{ .value = pa, .rc = .{ .concrete = .{ .op = .decref, .layout_idx = box_u64 } }, .next = s_dec_b } });
        const s_sum = try b.ll(sum, .num_int_add_wrap, &.{ va, vb }, s_dec_a);
        const s_ub_b = try b.ll(vb, .box_unbox_borrowed, &.{pb}, s_sum);
        const s_ub_a = try b.ll(va, .box_unbox_borrowed, &.{pa}, s_ub_b);
        const s_inc_b = try b.stmt(.{ .incref = .{ .value = pb, .rc = .{ .concrete = .{ .op = .incref, .layout_idx = box_u64 } }, .count = 1, .next = s_ub_a } });
        const s_inc_a = try b.stmt(.{ .incref = .{ .value = pa, .rc = .{ .concrete = .{ .op = .incref, .layout_idx = box_u64 } }, .count = 1, .next = s_inc_b } });
        break :blk try b.addProc(&.{ pa, pb }, &.{ pa, pb, va, vb, sum }, s_inc_a, .u64);
    };

    // `caller(x: U64, y: U64, heap_b: Box(U64)) -> U64`:
    // calls `read_pair(arena_a, heap_b)` (mask=1) AND `read_pair(arena_a, arena_b)` (mask=3).
    const caller = blk: {
        const px = try b.local(.u64);
        const py = try b.local(.u64);
        const p_heap_b = try b.local(box_u64);
        const a = try b.local(box_u64);
        const b2 = try b.local(box_u64);
        const r1 = try b.local(.u64);
        const r2 = try b.local(.u64);
        const total = try b.local(.u64);

        const s_ret = try b.stmt(.{ .ret = .{ .value = total } });
        const s_dec_b2 = try b.stmt(.{ .decref = .{ .value = b2, .rc = .{ .concrete = .{ .op = .decref, .layout_idx = box_u64 } }, .next = s_ret } });
        const s_dec_a = try b.stmt(.{ .decref = .{ .value = a, .rc = .{ .concrete = .{ .op = .decref, .layout_idx = box_u64 } }, .next = s_dec_b2 } });
        const s_tot = try b.ll(total, .num_int_add_wrap, &.{ r1, r2 }, s_dec_a);
        const s_c2 = try b.stmt(.{ .assign_call = .{
            .target = r2,
            .proc = read_pair,
            .args = try store.addLocalSpan(&.{ a, b2 }),
            .next = s_tot,
        } });
        const s_c1 = try b.stmt(.{ .assign_call = .{
            .target = r1,
            .proc = read_pair,
            .args = try store.addLocalSpan(&.{ a, p_heap_b }),
            .next = s_c2,
        } });
        const s_b2 = try b.ll(b2, .box_box, &.{py}, s_c1);
        const s_a = try b.ll(a, .box_box, &.{px}, s_b2);
        break :blk try b.addProc(&.{ px, py, p_heap_b }, &.{ px, py, p_heap_b, a, b2, r1, r2, total }, s_a, .u64);
    };

    // Non-analyzable root wrapper (`tail_carry = true`) keeps `h` on `.heap` while
    // exercising `caller` (and both read-only clones of `read_pair`) in `ArenaLirVm`.
    const root = blk: {
        const px = try b.local(.u64);
        const c7 = try b.local(.u64);
        const c99 = try b.local(.u64);
        const h = try b.local(box_u64);
        const res = try b.local(.u64);

        const s_ret = try b.stmt(.{ .ret = .{ .value = res } });
        const s_dec_h = try b.stmt(.{ .decref = .{ .value = h, .rc = .{ .concrete = .{ .op = .decref, .layout_idx = box_u64 } }, .next = s_ret } });
        const s_call = try b.stmt(.{ .assign_call = .{
            .target = res,
            .proc = caller,
            .args = try store.addLocalSpan(&.{ px, c7, h }),
            .next = s_dec_h,
        } });
        const s_h = try b.ll(h, .box_box, &.{c99}, s_call);
        const s_c99 = try b.litU64(c99, 99, s_h);
        const s_c7 = try b.litU64(c7, 7, s_c99);
        const rid = try b.addProc(&.{px}, &.{ px, c7, c99, h, res }, s_c7, .u64);
        store.getProcSpecPtr(rid).tail_carry = true;
        break :blk rid;
    };

    var vm_before = ArenaLirVm.init(allocator, &store, &layouts);
    defer vm_before.deinit();
    const before_stats = try vm_before.runRootU64(root, &.{10});

    const stats = try ArenaLower.run(allocator, &store, &layouts);
    try ArenaLower.verifyLowered(allocator, &store, &layouts);

    // Must specialize TWO distinct read-only variants of `read_pair` (mask=1 and mask=3),
    // keeping `p_heap_b`'s RC intact in the mask=1 variant!
    try testing.expectEqual(@as(u32, 2), stats.callee_arena_clones);
    try testing.expectEqual(@as(u32, 2), stats.stack_promoted_allocs);

    var vm_after = ArenaLirVm.init(allocator, &store, &layouts);
    defer vm_after.deinit();
    const after_stats = try vm_after.runRootU64(root, &.{10});
    try testing.expectEqual(before_stats.result, after_stats.result);
    try testing.expectEqual(@as(u64, (10 + 99) + (10 + 7)), after_stats.result);
    // Only `h` in `root` remains on the heap (1 heap alloc, cleanly freed with 0 leaks!).
    try testing.expectEqual(@as(usize, 1), after_stats.heap_allocs);
}

test "Stage 1B.4: adversarial TRMC pointer mutation, raw ptr return, and loop_forbids_reset soundness" {
    const allocator = testing.allocator;

    // 3a: `ptr_store` mutating a parameter-derived pointer MUST keep the stored box on `.heap`
    // and `verifyLowered` MUST reject forged promotion.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        const box_box = try layouts.insertBox(box_u64);
        const ptr_box = try layouts.insertPtr(box_u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const p_dst = try b.local(box_box);
        const x = try b.local(.u64);
        const raw = try b.local(ptr_box);
        const loc = try b.local(box_u64);
        const st = try b.local(.zst);

        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_store = try b.ll(st, .ptr_store, &.{ raw, loc }, s_ret);
        const s_loc = try b.ll(loc, .box_box, &.{x}, s_store);
        const s_cast = try b.ll(raw, .ptr_cast, &.{p_dst}, s_loc);
        _ = try b.addProc(&.{ p_dst, x }, &.{ p_dst, x, raw, loc, st }, s_cast, .u64);

        const stats = try ArenaLower.run(allocator, &store, &layouts);
        try ArenaLower.verifyLowered(allocator, &store, &layouts);
        try testing.expectEqual(@as(u32, 0), stats.stack_promoted_allocs);
        try testing.expectEqual(@as(u32, 0), stats.proc_arena_allocs);

        // Now forge `.stack_frame` on `s_loc` and confirm `verifyLowered` rejects it!
        store.getCFStmtPtr(s_loc).assign_low_level.extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .stack_frame });
        try testing.expectError(error.PromotedComponentHeapTainted, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // 3b: Returning a raw `ptr_alloca` pointer MUST keep stored boxes on `.heap`
    // and `verifyLowered` MUST reject forged promotion.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        const ptr_box = try layouts.insertPtr(box_u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const p = try b.local(ptr_box);
        const bx = try b.local(box_u64);
        const st = try b.local(.zst);

        const s_ret = try b.stmt(.{ .ret = .{ .value = p } });
        const s_store = try b.ll(st, .ptr_store, &.{ p, bx }, s_ret);
        const s_bx = try b.ll(bx, .box_box, &.{x}, s_store);
        const s_alloca = try b.ll(p, .ptr_alloca, &.{}, s_bx);
        const pid = try b.addProc(&.{x}, &.{ x, p, bx, st }, s_alloca, ptr_box);

        const stats = try ArenaLower.run(allocator, &store, &layouts);
        try ArenaLower.verifyLowered(allocator, &store, &layouts);
        try testing.expectEqual(@as(u32, 0), stats.stack_promoted_allocs);
        try testing.expectEqual(@as(u32, 0), stats.callee_arena_clones);

        // Forge `takes_caller_arena` + `.scoped_arena` on `s_bx` -> certifier must reject!
        store.setProcArenaInfo(pid, .{ .takes_caller_arena = true, .mark_count = 0 });
        store.getCFStmtPtr(s_bx).assign_low_level.extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena });
        try testing.expectError(error.PromotedComponentHeapTainted, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // 3c: Returning loop with a paired non-returning `list_with_capacity` + `box_box`
    // sharing a component inside the SAME loop: `loop_forbids_reset` MUST keep both
    // non-returning allocs on `.heap` (no arena reset inside the returning loop and no
    // heap/stack component mixing), while returning TRMC nodes still promote cleanly!
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        const ptr_box = try layouts.insertPtr(box_u64);
        const list_box = try layouts.insertList(box_u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const builder_proc = blk: {
            const jid: JoinPointId = @fromBackingInt(1);
            const pn = try b.local(.u64);
            const k = try b.local(.u64);
            const c0 = try b.local(.u64);
            const c1 = try b.local(.u64);
            const cond = try b.local(.bool);
            const k1 = try b.local(.u64);
            const head = try b.local(ptr_box);
            const hole = try b.local(ptr_box);
            const cell = try b.local(box_u64);
            const next_hole = try b.local(ptr_box);
            const final = try b.local(box_u64);
            const st1 = try b.local(.zst);
            const st2 = try b.local(.zst);
            const tmp_box = try b.local(box_u64);
            const tmp_list = try b.local(list_box);

            const s_ret = try b.stmt(.{ .ret = .{ .value = final } });
            const s_load = try b.ll(final, .ptr_load, &.{head}, s_ret);
            const s_store_end = try b.ll(st2, .ptr_store, &.{ hole, cell }, s_load);

            const s_back = try b.stmt(.{ .jump = .{ .target = jid } });
            const s_set_hole = try b.stmt(.{ .set_local = .{ .target = hole, .value = next_hole, .mode = .initialize_join_param, .next = s_back } });
            const s_set_k = try b.stmt(.{ .set_local = .{ .target = k, .value = k1, .mode = .initialize_join_param, .next = s_set_hole } });
            // Non-returning `assign_list([tmp_box])` paired with `tmp_box = box_box(k)` in the same returning loop!
            const s_tmp_list = try b.stmt(.{ .assign_list = .{
                .target = tmp_list,
                .elems = try store.addLocalSpan(&.{tmp_box}),
                .next = s_set_k,
            } });
            const s_tmp_box = try b.ll(tmp_box, .box_box, &.{k}, s_tmp_list);
            const s_store_node = try b.ll(st1, .ptr_store, &.{ hole, cell }, s_tmp_box);
            const s_cast = try b.ll(next_hole, .ptr_cast, &.{cell}, s_store_node);
            const s_cell = try b.ll(cell, .box_alloc_zeroed, &.{}, s_cast);
            const s_k1 = try b.ll(k1, .num_int_add_wrap, &.{ k, c1 }, s_cell);

            const s_sw = try b.stmt(.{ .switch_stmt = .{
                .cond = cond,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_k1 }}),
                .default_branch = s_store_end,
            } });
            const s_cmp = try b.ll(cond, .num_is_lt, &.{ k, pn }, s_sw);
            const s_enter = try b.stmt(.{ .jump = .{ .target = jid } });
            const s_init_cell = try b.ll(cell, .box_alloc_zeroed, &.{}, s_enter);
            const s_init_hole = try b.stmt(.{ .set_local = .{ .target = hole, .value = head, .mode = .initialize_join_param, .next = s_init_cell } });
            const s_init_k = try b.stmt(.{ .set_local = .{ .target = k, .value = c0, .mode = .initialize_join_param, .next = s_init_hole } });
            const s_alloca = try b.ll(head, .ptr_alloca, &.{}, s_init_k);
            const s_join = try b.stmt(.{ .join = .{
                .id = jid,
                .params = try store.addLocalSpan(&.{ k, hole }),
                .body = s_cmp,
                .remainder = s_alloca,
            } });
            const s_c1 = try b.litU64(c1, 1, s_join);
            const s_c0 = try b.litU64(c0, 0, s_c1);
            break :blk try b.addProc(
                &.{pn},
                &.{ pn, k, c0, c1, cond, k1, head, hole, cell, next_hole, final, st1, st2, tmp_box, tmp_list },
                s_c0,
                box_u64,
            );
        };

        const driver = blk: {
            const pn = try b.local(.u64);
            const res = try b.local(box_u64);
            const val = try b.local(.u64);
            const s_ret = try b.stmt(.{ .ret = .{ .value = val } });
            const s_ub = try b.ll(val, .box_unbox_borrowed, &.{res}, s_ret);
            const s_call = try b.stmt(.{ .assign_call = .{
                .target = res,
                .proc = builder_proc,
                .args = try store.addLocalSpan(&.{pn}),
                .next = s_ub,
            } });
            break :blk try b.addProc(&.{pn}, &.{ pn, res, val }, s_call, .u64);
        };
        _ = driver;

        const stats = try ArenaLower.run(allocator, &store, &layouts);
        try ArenaLower.verifyLowered(allocator, &store, &layouts);
        // `builder_proc` must still clone into caller's arena (mark_count = 0), and
        // `tmp_box` must NOT promote to `.stack_frame` because `tmp_list` stayed `.heap`!
        try testing.expectEqual(@as(u32, 1), stats.callee_arena_clones);
        try testing.expectEqual(@as(u32, 0), stats.stack_promoted_allocs);
        try testing.expectEqual(@as(u32, 0), stats.loop_arena_allocs);
    }

    // 3d: Forged `arena_exit(.reset_retaining_first_slab)` inside a returning TRMC loop
    // MUST be rejected by `verifyLowered` as `PromotedValueLiveAcrossArenaReset`.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        const ptr_box = try layouts.insertPtr(box_u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const jid: JoinPointId = @fromBackingInt(1);
        const pn = try b.local(.u64);
        const k = try b.local(.u64);
        const c0 = try b.local(.u64);
        const c1 = try b.local(.u64);
        const cond = try b.local(.bool);
        const k1 = try b.local(.u64);
        const head = try b.local(ptr_box);
        const hole = try b.local(ptr_box);
        const cell = try b.local(box_u64);
        const next_hole = try b.local(ptr_box);
        const final = try b.local(box_u64);
        const st1 = try b.local(.zst);

        const s_ret = try b.stmt(.{ .ret = .{ .value = final } });
        const s_exit_loop = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .reset, .next = s_ret } });
        const s_load = try b.ll(final, .ptr_load, &.{head}, s_exit_loop);

        const s_back = try b.stmt(.{ .jump = .{ .target = jid } });
        const s_reset_iter = try b.stmt(.{ .arena_exit = .{ .mark_slot = 0, .depth = 0, .mode = .reset_retaining_first_slab, .next = s_back } });
        const s_set_hole = try b.stmt(.{ .set_local = .{ .target = hole, .value = next_hole, .mode = .initialize_join_param, .next = s_reset_iter } });
        const s_set_k = try b.stmt(.{ .set_local = .{ .target = k, .value = k1, .mode = .initialize_join_param, .next = s_set_hole } });
        const s_store = try b.ll(st1, .ptr_store, &.{ hole, cell }, s_set_k);
        const s_cast = try b.ll(next_hole, .ptr_cast, &.{cell}, s_store);
        const s_cell = try b.stmt(.{ .assign_low_level = .{
            .target = cell,
            .op = .box_alloc_zeroed,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.box_alloc_zeroed.rcEffect()),
            .args = LIR.LocalSpan.empty(),
            .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena }),
            .next = s_cast,
        } });
        const s_k1 = try b.ll(k1, .num_int_add_wrap, &.{ k, c1 }, s_cell);

        const s_sw = try b.stmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_k1 }}),
            .default_branch = s_load,
        } });
        const s_cmp = try b.ll(cond, .num_is_lt, &.{ k, pn }, s_sw);
        const s_enter = try b.stmt(.{ .jump = .{ .target = jid } });
        const s_enter_mark = try b.stmt(.{ .arena_enter = .{ .mark_slot = 0, .depth = 0, .next = s_enter } });
        const s_init_hole = try b.stmt(.{ .set_local = .{ .target = hole, .value = head, .mode = .initialize_join_param, .next = s_enter_mark } });
        const s_init_k = try b.stmt(.{ .set_local = .{ .target = k, .value = c0, .mode = .initialize_join_param, .next = s_init_hole } });
        const s_alloca = try b.ll(head, .ptr_alloca, &.{}, s_init_k);
        const s_join = try b.stmt(.{ .join = .{
            .id = jid,
            .params = try store.addLocalSpan(&.{ k, hole }),
            .body = s_cmp,
            .remainder = s_alloca,
        } });
        const s_c1 = try b.litU64(c1, 1, s_join);
        const s_c0 = try b.litU64(c0, 0, s_c1);
        const pid = try b.addProc(
            &.{pn},
            &.{ pn, k, c0, c1, cond, k1, head, hole, cell, next_hole, final, st1 },
            s_c0,
            box_u64,
        );
        store.setProcArenaInfo(pid, .{ .takes_caller_arena = true, .mark_count = 1 });

        try testing.expectError(error.PromotedValueLiveAcrossArenaReset, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // 3e (P0-1a): `ptr_cast` pointer-to-int escape (`Box(U64) -> U64`) MUST keep the box on `.heap`
    // and `verifyLowered` MUST reject forged `.stack_frame` promotion.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const x = try b.local(.u64);
        const bx = try b.local(box_u64);
        const addr = try b.local(.u64);

        const s_ret = try b.stmt(.{ .ret = .{ .value = addr } });
        const s_cast = try b.ll(addr, .ptr_cast, &.{bx}, s_ret);
        const s_bx = try b.ll(bx, .box_box, &.{x}, s_cast);
        _ = try b.addProc(&.{x}, &.{ x, bx, addr }, s_bx, .u64);

        const stats = try ArenaLower.run(allocator, &store, &layouts);
        try ArenaLower.verifyLowered(allocator, &store, &layouts);
        try testing.expectEqual(@as(u32, 0), stats.stack_promoted_allocs);
        try testing.expectEqual(@as(u32, 0), stats.proc_arena_allocs);

        store.getCFStmtPtr(s_bx).assign_low_level.extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .stack_frame });
        try testing.expectError(error.PromotedComponentHeapTainted, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }

    // 3f (P0-1b): `ptr_cast` int-to-pointer forge (`U64 -> Ptr(Box(U64))`) followed by `ptr_store`
    // MUST keep the stored box on `.heap` and `verifyLowered` MUST reject forged promotion.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();
        const box_u64 = try layouts.insertBox(.u64);
        const ptr_box = try layouts.insertPtr(box_u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const addr = try b.local(.u64);
        const x = try b.local(.u64);
        const raw = try b.local(ptr_box);
        const loc = try b.local(box_u64);
        const st = try b.local(.zst);

        const s_ret = try b.stmt(.{ .ret = .{ .value = x } });
        const s_store = try b.ll(st, .ptr_store, &.{ raw, loc }, s_ret);
        const s_loc = try b.ll(loc, .box_box, &.{x}, s_store);
        const s_cast = try b.ll(raw, .ptr_cast, &.{addr}, s_loc);
        _ = try b.addProc(&.{ addr, x }, &.{ addr, x, raw, loc, st }, s_cast, .u64);

        const stats = try ArenaLower.run(allocator, &store, &layouts);
        try ArenaLower.verifyLowered(allocator, &store, &layouts);
        try testing.expectEqual(@as(u32, 0), stats.stack_promoted_allocs);
        try testing.expectEqual(@as(u32, 0), stats.proc_arena_allocs);

        store.getCFStmtPtr(s_loc).assign_low_level.extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .stack_frame });
        try testing.expectError(error.PromotedComponentHeapTainted, ArenaLower.verifyLowered(allocator, &store, &layouts));
    }
}

test "cyclic-only structural arena gate skips O(1) non-cyclic arena scopes while keeping stack promotion" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);
    const list_u64 = try layouts.insertList(.u64);
    var b: Builder = .{ .store = &store, .layouts = &layouts };

    // Acyclic 1-box returning helper: `make_one(x: U64) -> Box(U64)`.
    const make_one = blk: {
        const px = try b.local(.u64);
        const bx = try b.local(box_u64);
        const s_ret = try b.stmt(.{ .ret = .{ .value = bx } });
        const s_bx = try b.ll(bx, .box_box, &.{px}, s_ret);
        break :blk try b.addProc(&.{px}, &.{ px, bx }, s_bx, box_u64);
    };

    // Straight-line caller with:
    //   - non-cyclic `assign_list` (must stay `.heap`),
    //   - non-cyclic call to acyclic `make_one` (must stay `.heap`),
    //   - non-cyclic fixed-size `box_box` (must still `.stack_promote`).
    {
        const px = try b.local(.u64);
        const lst = try b.local(list_u64);
        const n = try b.local(.u64);
        const b_one = try b.local(box_u64);
        const v_one = try b.local(.u64);
        const b_stk = try b.local(box_u64);
        const v_stk = try b.local(.u64);
        const sum1 = try b.local(.u64);
        const sum2 = try b.local(.u64);

        const s_ret = try b.stmt(.{ .ret = .{ .value = sum2 } });
        const s_sum2 = try b.ll(sum2, .num_int_add_wrap, &.{ sum1, v_stk }, s_ret);
        const s_sum1 = try b.ll(sum1, .num_int_add_wrap, &.{ n, v_one }, s_sum2);
        const s_u_stk = try b.ll(v_stk, .box_unbox_borrowed, &.{b_stk}, s_sum1);
        const s_b_stk = try b.ll(b_stk, .box_box, &.{px}, s_u_stk);
        const s_u_one = try b.ll(v_one, .box_unbox_borrowed, &.{b_one}, s_b_stk);
        const s_c_one = try b.stmt(.{ .assign_call = .{
            .target = b_one,
            .proc = make_one,
            .args = try store.addLocalSpan(&.{px}),
            .next = s_u_one,
        } });
        const s_len = try b.ll(n, .list_len, &.{lst}, s_c_one);
        const s_lst = try b.stmt(.{ .assign_list = .{
            .target = lst,
            .elems = try store.addLocalSpan(&.{px}),
            .next = s_len,
        } });
        _ = try b.addProc(&.{px}, &.{ px, lst, n, b_one, v_one, b_stk, v_stk, sum1, sum2 }, s_lst, .u64);
    }

    _ = try Arc.insert(&store, &layouts, .{});

    const stats = try ArenaLower.run(allocator, &store, &layouts);
    try ArenaLower.verifyLowered(allocator, &store, &layouts);

    // Non-cyclic fixed-size box still stack-promotes; neither the single-shot list nor
    // the acyclic 1-box helper materializes a ScopedArena.
    try testing.expectEqual(@as(u32, 1), stats.stack_promoted_allocs);
    try testing.expectEqual(@as(u32, 0), stats.proc_arena_allocs);
    try testing.expectEqual(@as(u32, 0), stats.loop_arena_allocs);
    try testing.expectEqual(@as(u32, 0), stats.pass_arena_calls);
    try testing.expectEqual(@as(u32, 0), stats.callee_arena_clones);
}

test "growable list/str ops in cyclic loop and mutual-recursion SCC pass cyclic gate and verifyLowered" {
    const allocator = testing.allocator;

    // Part A: cyclic loop using `list_with_capacity` + `list_reserve_for_append` + `list_append_unsafe`
    // and `str_with_capacity` + `str_append` must promote to loop_iter_arena and pass `verifyLowered`.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();

        const list_u64 = try layouts.insertList(.u64);
        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const pn = try b.local(.u64);
        const pi = try b.local(.u64);
        const pacc = try b.local(.u64);
        const cond = try b.local(.bool);
        const c0 = try b.local(.u64);
        const c1 = try b.local(.u64);
        const l0 = try b.local(list_u64);
        const l1 = try b.local(list_u64);
        const l2 = try b.local(list_u64);
        const llen = try b.local(.u64);
        const s0 = try b.local(.str);
        const s_lit = try b.local(.str);
        const s1 = try b.local(.str);
        const slen = try b.local(.u64);
        const sum1 = try b.local(.u64);
        const acc_next = try b.local(.u64);
        const i_next = try b.local(.u64);

        const jp: JoinPointId = @fromBackingInt(1);
        const s_ret = try b.stmt(.{ .ret = .{ .value = pacc } });
        const s_jmp = try b.stmt(.{ .jump = .{ .target = jp } });
        const s_set_acc = try b.stmt(.{ .set_local = .{ .target = pacc, .value = acc_next, .mode = .initialize_join_param, .next = s_jmp } });
        const s_set_i = try b.stmt(.{ .set_local = .{ .target = pi, .value = i_next, .mode = .initialize_join_param, .next = s_set_acc } });
        const s_inext = try b.ll(i_next, .num_int_add_wrap, &.{ pi, c1 }, s_set_i);
        const s_anext = try b.ll(acc_next, .num_int_add_wrap, &.{ pacc, sum1 }, s_inext);
        const s_sum1 = try b.ll(sum1, .num_int_add_wrap, &.{ llen, slen }, s_anext);
        const s_slen = try b.ll(slen, .str_count_utf8_bytes, &.{s1}, s_sum1);
        const s_s1 = try b.ll(s1, .str_append, &.{ s0, s_lit }, s_slen);
        const str_payload = "growable-arena-string-payload!!";
        const s_slit = try b.stmt(.{ .assign_literal = .{
            .target = s_lit,
            .value = .{ .str_literal = try store.insertStringView(str_payload, 0, str_payload.len) },
            .next = s_s1,
        } });
        const s_s0 = try b.ll(s0, .str_with_capacity, &.{c1}, s_slit);
        const s_llen = try b.ll(llen, .list_len, &.{l2}, s_s0);
        const s_l2 = try b.ll(l2, .list_append_unsafe, &.{ l1, pi }, s_llen);
        const s_l1 = try b.ll(l1, .list_reserve_for_append, &.{ l0, c1 }, s_l2);
        const s_l0 = try b.ll(l0, .list_with_capacity, &.{c0}, s_l1);
        const s_c1 = try b.litU64(c1, 1, s_l0);
        const s_c0 = try b.litU64(c0, 0, s_c1);

        const branches = try store.addCFSwitchBranches(&.{
            .{ .value = 1, .body = s_c0 },
        });
        const s_sw = try b.stmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = branches,
            .default_branch = s_ret,
        } });
        const s_cmp = try b.ll(cond, .num_is_lt, &.{ pi, pn }, s_sw);

        const init_zero = try b.local(.u64);
        const s_enter = try b.stmt(.{ .jump = .{ .target = jp } });
        const s_init_acc = try b.stmt(.{ .set_local = .{ .target = pacc, .value = init_zero, .mode = .initialize_join_param, .next = s_enter } });
        const s_init_i = try b.stmt(.{ .set_local = .{ .target = pi, .value = init_zero, .mode = .initialize_join_param, .next = s_init_acc } });
        const s_iz = try b.litU64(init_zero, 0, s_init_i);
        const s_join = try b.stmt(.{ .join = .{
            .id = jp,
            .params = try store.addLocalSpan(&.{ pi, pacc }),
            .body = s_cmp,
            .remainder = s_iz,
        } });
        _ = try b.addProc(
            &.{pn},
            &.{ pn, pi, pacc, cond, c0, c1, l0, l1, l2, llen, s0, s_lit, s1, slen, sum1, acc_next, i_next, init_zero },
            s_join,
            .u64,
        );

        _ = try Arc.insert(&store, &layouts, .{});
        const stats = try ArenaLower.run(allocator, &store, &layouts);
        try ArenaLower.verifyLowered(allocator, &store, &layouts);
        try testing.expectEqual(@as(u32, 4), stats.loop_arena_allocs);
    }

    // Part B: mutual recursion SCC (`even_make <-> odd_make`) building a recursive
    // `Chain := [Nil, Cons(Box(Chain))]` must be classified `return_arena_unbounded = true`
    // via Tarjan SCC (size 2, no self-loop, no CFG loop) so a non-cyclic caller opens a `proc_scope` arena.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
        defer layouts.deinit();

        const chain_idx = try layouts.insertLayout(layout_mod.Layout.zst());
        const box_chain = try layouts.insertBox(chain_idx);
        const chain_tag = try layouts.putTagUnion(&.{ .zst, box_chain });
        layouts.layouts.set(@fromBackingInt(@as(u32, @backingInt(chain_idx))), layouts.getLayout(chain_tag));

        var b: Builder = .{ .store = &store, .layouts = &layouts };

        const even_pn = try b.local(.u64);
        const even_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(100),
            .args = try store.addLocalSpan(&.{even_pn}),
            .frame_locals = try store.addLocalSpan(&.{even_pn}),
            .body = .none,
            .ret_layout = chain_idx,
        }, .none);
        const odd_pn = try b.local(.u64);
        const odd_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(101),
            .args = try store.addLocalSpan(&.{odd_pn}),
            .frame_locals = try store.addLocalSpan(&.{odd_pn}),
            .body = .none,
            .ret_layout = chain_idx,
        }, .none);

        // Build `even_make(n)`: if n == 0 -> Nil else Cons(Box(odd_make(n - 1)))
        {
            const c0 = try b.local(.u64);
            const c1 = try b.local(.u64);
            const is_z = try b.local(.bool);
            const nil_val = try b.local(chain_idx);
            const nm1 = try b.local(.u64);
            const child = try b.local(chain_idx);
            const boxed = try b.local(box_chain);
            const cons_val = try b.local(chain_idx);

            const s_ret0 = try b.stmt(.{ .ret = .{ .value = nil_val } });
            const s_nil = try b.stmt(.{ .assign_tag = .{
                .target = nil_val,
                .variant_index = 0,
                .discriminant = 0,
                .payload = null,
                .next = s_ret0,
            } });
            const s_ret1 = try b.stmt(.{ .ret = .{ .value = cons_val } });
            const s_cons = try b.stmt(.{ .assign_tag = .{
                .target = cons_val,
                .variant_index = 1,
                .discriminant = 1,
                .payload = boxed,
                .next = s_ret1,
            } });
            const s_box = try b.ll(boxed, .box_box, &.{child}, s_cons);
            const s_call = try b.stmt(.{ .assign_call = .{
                .target = child,
                .proc = odd_id,
                .args = try store.addLocalSpan(&.{nm1}),
                .next = s_box,
            } });
            const s_sub = try b.ll(nm1, .num_int_sub_wrap, &.{ even_pn, c1 }, s_call);
            const branches = try store.addCFSwitchBranches(&.{
                .{ .value = 1, .body = s_nil },
            });
            const s_sw = try b.stmt(.{ .switch_stmt = .{ .cond = is_z, .branches = branches, .default_branch = s_sub } });
            const s_cmp = try b.ll(is_z, .num_is_eq, &.{ even_pn, c0 }, s_sw);
            const s_c1 = try b.litU64(c1, 1, s_cmp);
            const s_c0 = try b.litU64(c0, 0, s_c1);

            const spec = store.getProcSpecPtr(even_id);
            spec.frame_locals = try store.addLocalSpan(&.{ even_pn, c0, c1, is_z, nil_val, nm1, child, boxed, cons_val });
            spec.body = .some(s_c0);
        }
        // Build `odd_make(n)`: if n == 0 -> Nil else Cons(Box(even_make(n - 1)))
        {
            const c0 = try b.local(.u64);
            const c1 = try b.local(.u64);
            const is_z = try b.local(.bool);
            const nil_val = try b.local(chain_idx);
            const nm1 = try b.local(.u64);
            const child = try b.local(chain_idx);
            const boxed = try b.local(box_chain);
            const cons_val = try b.local(chain_idx);

            const s_ret0 = try b.stmt(.{ .ret = .{ .value = nil_val } });
            const s_nil = try b.stmt(.{ .assign_tag = .{
                .target = nil_val,
                .variant_index = 0,
                .discriminant = 0,
                .payload = null,
                .next = s_ret0,
            } });
            const s_ret1 = try b.stmt(.{ .ret = .{ .value = cons_val } });
            const s_cons = try b.stmt(.{ .assign_tag = .{
                .target = cons_val,
                .variant_index = 1,
                .discriminant = 1,
                .payload = boxed,
                .next = s_ret1,
            } });
            const s_box = try b.ll(boxed, .box_box, &.{child}, s_cons);
            const s_call = try b.stmt(.{ .assign_call = .{
                .target = child,
                .proc = even_id,
                .args = try store.addLocalSpan(&.{nm1}),
                .next = s_box,
            } });
            const s_sub = try b.ll(nm1, .num_int_sub_wrap, &.{ odd_pn, c1 }, s_call);
            const branches = try store.addCFSwitchBranches(&.{
                .{ .value = 1, .body = s_nil },
            });
            const s_sw = try b.stmt(.{ .switch_stmt = .{ .cond = is_z, .branches = branches, .default_branch = s_sub } });
            const s_cmp = try b.ll(is_z, .num_is_eq, &.{ odd_pn, c0 }, s_sw);
            const s_c1 = try b.litU64(c1, 1, s_cmp);
            const s_c0 = try b.litU64(c0, 0, s_c1);

            const spec = store.getProcSpecPtr(odd_id);
            spec.frame_locals = try store.addLocalSpan(&.{ odd_pn, c0, c1, is_z, nil_val, nm1, child, boxed, cons_val });
            spec.body = .some(s_c0);
        }
        // Non-cyclic caller calling `even_make(n)` and inspecting its discriminant.
        {
            const pn = try b.local(.u64);
            const ch = try b.local(chain_idx);
            const disc = try b.local(.u8);
            const s_ret = try b.stmt(.{ .ret = .{ .value = disc } });
            const s_disc = try b.stmt(.{ .assign_ref = .{ .target = disc, .op = .discriminant(ch), .next = s_ret } });
            const s_call = try b.stmt(.{ .assign_call = .{
                .target = ch,
                .proc = even_id,
                .args = try store.addLocalSpan(&.{pn}),
                .next = s_disc,
            } });
            _ = try b.addProc(&.{pn}, &.{ pn, ch, disc }, s_call, .u8);
        }

        _ = try Arc.insert(&store, &layouts, .{});
        const stats = try ArenaLower.run(allocator, &store, &layouts);
        try ArenaLower.verifyLowered(allocator, &store, &layouts);
        try testing.expect(stats.pass_arena_calls >= 1);
        try testing.expectEqual(@as(u32, 2), stats.callee_arena_clones);
    }
}

//! Reads of mutable variables, for type error reports. A `var` is never
//! generalized, even when it holds a function, so every read of one shares
//! its single type. When two reads give that type two incompatible kinds of
//! value, the report names the variable, because the variable is why those
//! uses had to agree. These walks run only while a report is built.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const can = @import("can");
const collections = @import("collections");

const CIR = can.CIR;
const Node = can.CIR.Node;
const Ident = base.Ident;
const Region = base.Region;
const Allocator = std.mem.Allocator;
const OptionalU32 = collections.OptionalU32;

/// A call whose callee reads a mutable variable.
pub const VarCall = struct {
    call: CIR.Expr.Idx,
    /// The variable's binder.
    binder: CIR.Pattern.Idx,
    /// The variable's name.
    ident: Ident.Idx,
};

/// The mutable variable `call`'s callee reads, when it reads one.
pub fn calleeVar(store: *const CIR.NodeStore, call: CIR.Expr.Idx) ?VarCall {
    if (store.exprKind(call) != .e_call) return null;
    const callee = store.exprView(call).e_call.get(.func);
    if (store.exprKind(callee) != .e_lookup_local) return null;
    const binder = store.exprView(callee).e_lookup_local.get(.pattern_idx);
    if (store.patternKind(binder) != .var_assign) return null;
    return .{
        .call = call,
        .binder = binder,
        .ident = store.patternView(binder).var_assign.get(.ident),
    };
}

/// The calls to mutable variables in a module, by where their arguments are, so
/// that finding the call around a region does not look at the whole module.
pub const VarCalls = struct {
    /// Every argument of such a call, by its start and then its call's, outer
    /// ones first.
    arguments: std.ArrayListUnmanaged(Argument) = .empty,
    /// How many leading nodes of the module were looked at.
    nodes: u32 = 0,
    /// How many nodes and arguments were looked at.
    test_work: if (builtin.is_test) usize else void = if (builtin.is_test) 0 else {},

    const Argument = struct {
        region: Region,
        call_region: Region,
        call: CIR.Expr.Idx,
        /// The nearest earlier argument that ends after this one.
        longer: OptionalU32 = .none,

        fn before(_: void, a: Argument, b: Argument) bool {
            if (a.region.start.offset != b.region.start.offset) return a.region.start.offset < b.region.start.offset;
            if (a.region.end.offset != b.region.end.offset) return a.region.end.offset > b.region.end.offset;
            if (a.call_region.start.offset != b.call_region.start.offset) return a.call_region.start.offset < b.call_region.start.offset;
            return a.call_region.end.offset > b.call_region.end.offset;
        }
    };

    /// Free the arguments.
    pub fn deinit(self: *VarCalls, gpa: Allocator) void {
        self.arguments.deinit(gpa);
    }

    /// Take in the nodes `store` gained.
    pub fn update(self: *VarCalls, gpa: Allocator, store: *const CIR.NodeStore) Allocator.Error!void {
        const known = self.arguments.items.len;
        var raw: u32 = @max(self.nodes, Node.first_idx);
        while (raw < store.nodes.len()) : (raw += 1) {
            if (builtin.is_test) self.test_work += 1;
            const node_idx: Node.Idx = @fromBackingInt(@intCast(raw));
            if (store.nodes.get(node_idx).tag != .expr_call) continue;
            const var_call = calleeVar(store, @fromBackingInt(@intCast(raw))) orelse continue;
            for (store.sliceExpr(store.exprView(var_call.call).e_call.get(.args))) |arg| {
                try self.arguments.append(gpa, .{
                    .region = store.getExprRegion(arg),
                    .call_region = store.getExprRegion(var_call.call),
                    .call = var_call.call,
                });
            }
        }
        self.nodes = raw;
        if (self.arguments.items.len == known) return;
        std.sort.pdq(Argument, self.arguments.items, {}, Argument.before);
        for (self.arguments.items, 0..) |*argument, index| {
            argument.longer = if (index == 0) .none else self.endingAt(@intCast(index - 1), argument.region.end.offset + 1);
        }
    }

    /// The innermost call to a mutable variable that has `region` inside one of
    /// its arguments.
    pub fn withArgument(self: *VarCalls, store: *const CIR.NodeStore, region: Region) ?VarCall {
        const arguments = self.arguments.items;
        var low: usize = 0;
        var high = arguments.len;
        while (low < high) {
            const middle = low + (high - low) / 2;
            if (arguments[middle].region.start.offset <= region.start.offset) low = middle + 1 else high = middle;
        }
        while (low != 0) {
            const index = self.endingAt(@intCast(low - 1), region.end.offset).get() orelse return null;
            // A call that a rejection replaced is no call any more.
            if (calleeVar(store, arguments[index].call)) |var_call| return var_call;
            low = index;
        }
        return null;
    }

    /// The nearest argument at or before `from` that ends at `end` or later.
    fn endingAt(self: *VarCalls, from: u32, end: u32) OptionalU32 {
        var next: OptionalU32 = .some(from);
        while (next.get()) |index| {
            if (builtin.is_test) self.test_work += 1;
            const argument = self.arguments.items[index];
            if (argument.region.end.offset >= end) break;
            next = argument.longer;
        }
        return next;
    }
};

/// Whether the program reads the mutable variable bound at `binder` more
/// than once.
pub fn hasSeveralReads(store: *const CIR.NodeStore, binder: CIR.Pattern.Idx) bool {
    var reads: u32 = 0;
    var raw: u32 = Node.first_idx;
    while (raw < store.nodes.len()) : (raw += 1) {
        const node_idx: Node.Idx = @fromBackingInt(@intCast(raw));
        if (store.nodes.get(node_idx).tag != .expr_var) continue;
        const lookup: CIR.Expr.Idx = @fromBackingInt(@intCast(raw));
        if (store.exprView(lookup).e_lookup_local.get(.pattern_idx) != binder) continue;
        reads += 1;
        if (reads > 1) return true;
    }
    return false;
}

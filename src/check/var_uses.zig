//! Reads of mutable variables, for type error reports. A `var` is never
//! generalized, even when it holds a function, so every read of one shares
//! its single type. When two reads give that type two incompatible kinds of
//! value, the report names the variable, because the variable is why those
//! uses had to agree. These walks run only while a report is built.

const base = @import("base");
const can = @import("can");

const CIR = can.CIR;
const Node = can.CIR.Node;
const Ident = base.Ident;
const Region = base.Region;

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

/// The innermost call to a mutable variable that has `region` inside one of
/// its arguments.
pub fn varCallWithArgument(store: *const CIR.NodeStore, region: Region) ?VarCall {
    var innermost: ?VarCall = null;
    var innermost_len: u32 = 0;
    var raw: u32 = Node.first_idx;
    while (raw < store.nodes.len()) : (raw += 1) {
        const node_idx: Node.Idx = @fromBackingInt(@intCast(raw));
        if (store.nodes.get(node_idx).tag != .expr_call) continue;
        const var_call = calleeVar(store, @fromBackingInt(@intCast(raw))) orelse continue;
        for (store.sliceExpr(store.exprView(var_call.call).e_call.get(.args))) |arg| {
            if (!contains(store.getExprRegion(arg), region)) continue;
            const call_region = store.getExprRegion(var_call.call);
            const len = call_region.end.offset - call_region.start.offset;
            if (innermost == null or len < innermost_len) {
                innermost = var_call;
                innermost_len = len;
            }
        }
    }
    return innermost;
}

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

fn contains(outer: Region, inner: Region) bool {
    return outer.start.offset <= inner.start.offset and inner.end.offset <= outer.end.offset;
}

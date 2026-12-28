//! Block statement generator for typed Roc function bodies and top-level
//! `expect` statements.
//!
//! Composes small, guaranteed-terminating imperative/control-flow statements:
//! - annotated local bindings (`v : T; v = expr`)
//! - unannotated local helper lambdas (polymorphic multi-type & capturing)
//! - mutable `var $v = ...` declarations and reassignments (`$v = ...`)
//! - bounded `for` loops over small lists (including refcounted elements)
//! - bounded countdown `while` loops (`var $c = k; while $c > 0.U64 { ... }`)
//! - early `return` inside `if` / `for` branches
//! - `?` try-propagation (including differing error tag rows that widen)
//! - `dbg` statements (disabled in `eval_safe` mode)
//! - guarded unreachable `crash` (disabled in `eval_safe` mode)
//! - guaranteed-passing top-level `expect` statements

const std = @import("std");
const FuzzReader = @import("../FuzzReader.zig");
const Symbols = @import("Symbols.zig");
const Types = @import("Types.zig");
const Patterns = @import("Patterns.zig");

pub const Symbol = Symbols.Symbol;
pub const SymbolGen = Symbols.SymbolGen;
pub const TypeId = Types.TypeId;
pub const TypeTable = Types.TypeTable;
pub const ExprContext = Types.ExprContext;

/// Emit a block `{ stmts...; final_expr }` for a function body.
/// `allow_return` must be true only at the top level of a function/lambda body
/// so `return` and `?` target `result_type`.
pub fn writeBlockBody(
    gen: anytype,
    result_type: TypeId,
    params: ExprContext,
    fuel: u8,
    visible_methods: usize,
    allow_return: bool,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    var ctx = params;
    const stmt_count = if (fuel == 0) 0 else reader.intRangeAtMost(u8, 0, 3);
    if (stmt_count == 0) {
        try gen.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
        return;
    }

    try gen.write("{\n");

    // When returning `Try(ok, err)` at function-body level, frequently emit `?`
    // propagation statements (including differing error rows that widen!).
    if (allow_return and gen.types.get(result_type) == .try_type and reader.boolean()) {
        ctx = try emitTryQuestionStmts(gen, result_type, ctx, fuel - 1, visible_methods, reader, syms);
    }

    for (0..stmt_count) |_| {
        const stmt_fuel = reader.intRangeAtMost(u8, 0, fuel - 1);
        ctx = try emitStatement(gen, result_type, ctx, stmt_fuel, visible_methods, allow_return, reader, syms);
    }

    try gen.writeIndent(2);
    if (!gen.eval_safe and reader.intRangeAtMost(u8, 0, 15) == 0) {
        // Guarded unreachable `crash` expression (never executes at CTFE or runtime).
        try gen.write("if U64.is_gt(0.U64, 1.U64) { crash \"\" } else (");
        try gen.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
        try gen.write(")\n");
    } else {
        try gen.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
        try gen.write("\n");
    }
    try gen.writeIndent(1);
    try gen.write("}");
}

fn emitStatement(
    gen: anytype,
    result_type: TypeId,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    allow_return: bool,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!ExprContext {
    switch (reader.intRangeAtMost(u8, 0, 7)) {
        0 => return emitAnnotatedLocal(gen, ctx, fuel, visible_methods, reader, syms),
        1 => return emitUnannotatedLocalHelper(gen, ctx, fuel, visible_methods, reader, syms),
        2 => return emitMutableVarAndReassign(gen, ctx, fuel, visible_methods, reader, syms),
        3 => return emitBoundedForLoop(gen, result_type, ctx, fuel, visible_methods, allow_return, reader, syms),
        4 => return emitBoundedWhileLoop(gen, ctx, fuel, visible_methods, reader, syms),
        5 => {
            if (allow_return) {
                try emitEarlyReturn(gen, result_type, ctx, fuel, visible_methods, reader, syms);
                return ctx;
            }
            return emitAnnotatedLocal(gen, ctx, fuel, visible_methods, reader, syms);
        },
        6 => {
            if (!gen.eval_safe or reader.intRangeAtMost(u8, 0, 3) == 1) {
                try emitDbgStmt(gen, ctx, fuel, visible_methods, reader, syms);
                return ctx;
            }
            return emitMutableVarAndReassign(gen, ctx, fuel, visible_methods, reader, syms);
        },
        7 => {
            if (allow_return and gen.types.get(result_type) == .try_type) {
                return emitTryQuestionStmts(gen, result_type, ctx, fuel, visible_methods, reader, syms);
            }
            return emitUnannotatedLocalHelper(gen, ctx, fuel, visible_methods, reader, syms);
        },
        else => unreachable,
    }
}

fn emitAnnotatedLocal(
    gen: anytype,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!ExprContext {
    const local = syms.fresh(.value);
    const local_type = gen.pickBlockLocalType(ctx.effectful, reader);

    try gen.writeIndent(2);
    try Patterns.writeBindingSymbol(&gen.types, gen.currentOutput(), gen.allocator, local, local_type);
    try gen.write(" : ");
    try gen.writeType(local_type);
    try gen.write("\n");
    try gen.writeIndent(2);
    try Patterns.writeBindingSymbol(&gen.types, gen.currentOutput(), gen.allocator, local, local_type);
    try gen.write(" = ");
    try gen.genExpr(local_type, ctx, fuel, visible_methods, reader, syms);
    try gen.write("\n");

    return ctx.extend(local, local_type);
}

/// Emit an unannotated local lambda helper `f = |x| ...` and use it at 1 or 2
/// distinct concrete types (exercising let-polymorphism and closure capture).
fn emitUnannotatedLocalHelper(
    gen: anytype,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!ExprContext {
    const fn_sym = syms.fresh(.value);
    const arg_sym = syms.fresh(.value);

    switch (reader.intRangeAtMost(u8, 0, 2)) {
        0 => {
            // Polymorphic unannotated helper `f = |x| Str.inspect(x)` (optionally
            // capturing an outer `Str` from `ctx`), called at 2 distinct concrete types!
            try gen.writeIndent(2);
            try gen.writeSymbol(fn_sym);
            try gen.write(" = |");
            try gen.writeSymbol(arg_sym);
            try gen.write("| ");
            if (ctx.chooseSymbol(gen.types.str_id, reader)) |captured_str| {
                try gen.write("Str.concat(");
                try gen.writeSymbol(captured_str);
                try gen.write(", Str.inspect(");
                try gen.writeSymbol(arg_sym);
                try gen.write("))\n");
            } else {
                try gen.write("Str.inspect(");
                try gen.writeSymbol(arg_sym);
                try gen.write(")\n");
            }

            const t0 = gen.pickConcreteLocalType(reader);
            const t1 = gen.pickDistinctConcreteLocalType(t0, reader);
            const out_sym = syms.fresh(.value);
            try gen.writeIndent(2);
            try gen.writeSymbol(out_sym);
            try gen.write(" : Str\n");
            try gen.writeIndent(2);
            try gen.writeSymbol(out_sym);
            try gen.write(" = Str.concat(");
            try gen.writeSymbol(fn_sym);
            try gen.write("(");
            try gen.writeTypedExpr(t0, ctx, fuel, visible_methods, reader, syms);
            try gen.write("), ");
            try gen.writeSymbol(fn_sym);
            try gen.write("(");
            try gen.writeTypedExpr(t1, ctx, fuel, visible_methods, reader, syms);
            try gen.write("))\n");
            return ctx.extend(out_sym, gen.types.str_id);
        },
        1 => {
            // Polymorphic unannotated helper `f = |x| (x, x)` called at 2 distinct types!
            try gen.writeIndent(2);
            try gen.writeSymbol(fn_sym);
            try gen.write(" = |");
            try gen.writeSymbol(arg_sym);
            try gen.write("| (");
            try gen.writeSymbol(arg_sym);
            try gen.write(", ");
            try gen.writeSymbol(arg_sym);
            try gen.write(")\n");

            const t0 = gen.pickConcreteLocalType(reader);
            const t1 = gen.pickDistinctConcreteLocalType(t0, reader);
            const pair0_t = try gen.types.makeTuple(&.{ t0, t0 });
            const pair1_t = try gen.types.makeTuple(&.{ t1, t1 });
            const r0 = syms.fresh(.value);
            const r1 = syms.fresh(.value);

            try gen.writeIndent(2);
            try gen.writeSymbol(r0);
            try gen.write(" : ");
            try gen.writeType(pair0_t);
            try gen.write("\n");
            try gen.writeIndent(2);
            try gen.writeSymbol(r0);
            try gen.write(" = ");
            try gen.writeSymbol(fn_sym);
            try gen.write("(");
            try gen.genExpr(t0, ctx, fuel, visible_methods, reader, syms);
            try gen.write(")\n");

            try gen.writeIndent(2);
            try gen.writeSymbol(r1);
            try gen.write(" : ");
            try gen.writeType(pair1_t);
            try gen.write("\n");
            try gen.writeIndent(2);
            try gen.writeSymbol(r1);
            try gen.write(" = ");
            try gen.writeSymbol(fn_sym);
            try gen.write("(");
            try gen.genExpr(t1, ctx, fuel, visible_methods, reader, syms);
            try gen.write(")\n");

            return ctx.extend(r0, pair0_t).extend(r1, pair1_t);
        },
        2 => {
            // Monomorphic unannotated capturing closure bound to `fn_sym` and
            // added directly to `ctx` as a first-class function value!
            const param_t = gen.types.u64_id;
            const res_t = if (reader.boolean()) gen.types.u64_id else gen.types.str_id;
            const fn_t = try gen.types.makeFunc(&.{param_t}, res_t, false);
            const body_ctx = ctx.pure().extend(arg_sym, param_t);

            try gen.writeIndent(2);
            try gen.writeSymbol(fn_sym);
            try gen.write(" = |");
            try gen.writeSymbol(arg_sym);
            try gen.write("| ");
            if (res_t == gen.types.u64_id) {
                try gen.write("U64.plus_wrap(");
                try gen.writeSymbol(arg_sym);
                try gen.write(", ");
                try gen.genExpr(gen.types.u64_id, body_ctx, fuel, visible_methods, reader, syms);
                try gen.write(")\n");
            } else {
                try gen.write("Str.concat(U64.to_str(");
                try gen.writeSymbol(arg_sym);
                try gen.write("), ");
                try gen.genExpr(gen.types.str_id, body_ctx, fuel, visible_methods, reader, syms);
                try gen.write(")\n");
            }
            return ctx.extend(fn_sym, fn_t);
        },
        else => unreachable,
    }
}

/// Emit `var $v = <typed_expr>` followed by one or two reassignments `$v = <expr>`.
fn emitMutableVarAndReassign(
    gen: anytype,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!ExprContext {
    const var_sym = syms.fresh(.mutable_var);
    const var_type = gen.pickConcreteLocalType(reader);

    try gen.writeIndent(2);
    try gen.write("var ");
    try gen.writeSymbol(var_sym);
    try gen.write(" = ");
    try gen.writeTypedExpr(var_type, ctx, fuel, visible_methods, reader, syms);
    try gen.write("\n");

    const next_ctx = ctx.extend(var_sym, var_type);

    // Reassign `$v` unconditionally or inside an `if` branch.
    if (reader.boolean()) {
        try gen.writeIndent(2);
        try gen.writeSymbol(var_sym);
        try gen.write(" = ");
        try gen.genExpr(var_type, next_ctx, fuel, visible_methods, reader, syms);
        try gen.write("\n");
    } else {
        try gen.writeIndent(2);
        try gen.write("if ");
        try gen.genExpr(gen.types.bool_id, next_ctx, 0, visible_methods, reader, syms);
        try gen.write(" {\n");
        try gen.writeIndent(3);
        try gen.writeSymbol(var_sym);
        try gen.write(" = ");
        try gen.genExpr(var_type, next_ctx, fuel, visible_methods, reader, syms);
        try gen.write("\n");
        try gen.writeIndent(2);
        try gen.write("}\n");
    }

    return next_ctx;
}

/// Emit a bounded `for` loop over a small 0..3-element list (often refcounted
/// elements like `Str`, `List(U64)`, or a record) mutating a `var` accumulator.
fn emitBoundedForLoop(
    gen: anytype,
    result_type: TypeId,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    allow_return: bool,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!ExprContext {
    const acc_sym = syms.fresh(.mutable_var);
    const elem_sym = syms.fresh(.value);
    const acc_type = gen.pickConcreteLocalType(reader);

    // Bias element type toward refcounted types (`Str` or pool types) to stress ARC in loops.
    const elem_type = if (reader.boolean())
        gen.types.str_id
    else
        gen.pickConcreteLocalType(reader);
    const list_type = try gen.types.makeList(elem_type);
    const list_sym = syms.fresh(.value);
    const item_count = reader.intRangeAtMost(usize, 1, 3);

    try gen.writeIndent(2);
    try gen.write("var ");
    try gen.writeSymbol(acc_sym);
    try gen.write(" = ");
    try gen.writeTypedExpr(acc_type, ctx, fuel, visible_methods, reader, syms);
    try gen.write("\n");

    try gen.writeIndent(2);
    try gen.writeSymbol(list_sym);
    try gen.write(" : ");
    try gen.writeType(list_type);
    try gen.write("\n");
    try gen.writeIndent(2);
    try gen.writeSymbol(list_sym);
    try gen.write(" = [");
    for (0..item_count) |i| {
        if (i > 0) try gen.write(", ");
        try gen.genExpr(elem_type, ctx, fuel, visible_methods, reader, syms);
    }
    try gen.write("]\n");

    const next_ctx = ctx.extend(acc_sym, acc_type);
    const loop_ctx = next_ctx.extend(elem_sym, elem_type);

    try gen.writeIndent(2);
    try gen.write("for ");
    try Patterns.writeBindingSymbol(&gen.types, gen.currentOutput(), gen.allocator, elem_sym, elem_type);
    try gen.write(" in ");
    try gen.writeSymbol(list_sym);
    try gen.write(" {\n");

    if (allow_return and reader.intRangeAtMost(u8, 0, 3) == 0) {
        try gen.writeIndent(3);
        try gen.write("if ");
        try gen.genExpr(gen.types.bool_id, loop_ctx, 0, visible_methods, reader, syms);
        try gen.write(" {\n");
        try gen.writeIndent(4);
        try gen.write("return ");
        try gen.genExpr(result_type, loop_ctx, fuel, visible_methods, reader, syms);
        try gen.write("\n");
        try gen.writeIndent(3);
        try gen.write("}\n");
    }

    try gen.writeIndent(3);
    try gen.writeSymbol(acc_sym);
    try gen.write(" = ");
    try gen.genExpr(acc_type, loop_ctx, fuel, visible_methods, reader, syms);
    try gen.write("\n");

    try gen.writeIndent(2);
    try gen.write("}\n");

    return next_ctx;
}

/// Emit a bounded countdown `while` loop (`cnt` starts in `1..4` and strictly
/// decrements by 1 each iteration, guaranteeing termination).
fn emitBoundedWhileLoop(
    gen: anytype,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!ExprContext {
    const cnt_sym = syms.fresh(.mutable_var);
    const acc_sym = syms.fresh(.mutable_var);
    const acc_type = gen.pickConcreteLocalType(reader);
    const bound = reader.intRangeAtMost(u8, 1, 4);

    try gen.writeIndent(2);
    try gen.write("var ");
    try gen.writeSymbol(cnt_sym);
    try gen.currentOutput().print(gen.allocator, " = {d}.U64\n", .{bound});

    try gen.writeIndent(2);
    try gen.write("var ");
    try gen.writeSymbol(acc_sym);
    try gen.write(" = ");
    try gen.writeTypedExpr(acc_type, ctx, fuel, visible_methods, reader, syms);
    try gen.write("\n");

    const next_ctx = ctx.extend(acc_sym, acc_type);
    const loop_ctx = next_ctx.extend(cnt_sym, gen.types.u64_id);

    try gen.writeIndent(2);
    try gen.write("while U64.is_gt(");
    try gen.writeSymbol(cnt_sym);
    try gen.write(", 0.U64) {\n");

    try gen.writeIndent(3);
    try gen.writeSymbol(cnt_sym);
    try gen.write(" = U64.minus_wrap(");
    try gen.writeSymbol(cnt_sym);
    try gen.write(", 1.U64)\n");

    try gen.writeIndent(3);
    try gen.writeSymbol(acc_sym);
    try gen.write(" = ");
    try gen.genExpr(acc_type, loop_ctx, fuel, visible_methods, reader, syms);
    try gen.write("\n");

    try gen.writeIndent(2);
    try gen.write("}\n");

    return next_ctx;
}

/// Emit an early `return` inside an `if` branch (or inside a `match` branch).
fn emitEarlyReturn(
    gen: anytype,
    result_type: TypeId,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    if (reader.boolean()) {
        try gen.writeIndent(2);
        try gen.write("if ");
        try gen.genExpr(gen.types.bool_id, ctx, fuel, visible_methods, reader, syms);
        try gen.write(" {\n");
        try gen.writeIndent(3);
        try gen.write("return ");
        try gen.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
        try gen.write("\n");
        try gen.writeIndent(2);
        try gen.write("}\n");
    } else {
        // Early return inside a `match` arm (discarding `{}` result so statement type is `{}`).
        try gen.writeIndent(2);
        try gen.write("match ");
        try gen.genExpr(gen.types.bool_id, ctx, 0, visible_methods, reader, syms);
        try gen.write(" {\n");
        try gen.writeIndent(3);
        try gen.write("True => {\n");
        try gen.writeIndent(4);
        try gen.write("return ");
        try gen.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
        try gen.write("\n");
        try gen.writeIndent(3);
        try gen.write("}\n");
        try gen.writeIndent(3);
        try gen.write("False => {}\n");
        try gen.writeIndent(2);
        try gen.write("}\n");
    }
}

/// Emit `dbg` statement:
/// - In `!eval_safe`: concrete typed value, uncalled polymorphic lambda, or
///   closure capturing an in-scope local.
/// - In `eval_safe`: deterministic closure only (prints `<function>` across
///   all backends and strategies).
fn emitDbgStmt(
    gen: anytype,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    if (gen.eval_safe) {
        const p_sym = syms.fresh(.value);
        try gen.writeIndent(2);
        try gen.write("dbg (|");
        try gen.writeSymbol(p_sym);
        try gen.write("| ");
        if (ctx.arity > 0 and reader.boolean()) {
            const idx = reader.intRangeLessThan(usize, 0, ctx.arity);
            const cap_sym = ctx.args[idx];
            const cap_typ = ctx.arg_types[idx];
            try gen.write("(");
            try Patterns.writeBindingSymbol(&gen.types, gen.currentOutput(), gen.allocator, cap_sym, cap_typ);
            try gen.write(", U64.plus_wrap(");
            try gen.writeSymbol(p_sym);
            try gen.write(", 1.U64))");
        } else {
            try gen.writeSymbol(p_sym);
        }
        try gen.write(")\n");
        return;
    }

    switch (reader.intRangeAtMost(u8, 0, 2)) {
        0 => {
            const dbg_type = gen.pickConcreteLocalType(reader);
            try gen.writeIndent(2);
            try gen.write("dbg ");
            try gen.writeTypedExpr(dbg_type, ctx, fuel, visible_methods, reader, syms);
            try gen.write("\n");
        },
        1 => {
            try gen.writeIndent(2);
            if (reader.boolean()) {
                const v_sym = syms.fresh(.value);
                try gen.write("dbg (|");
                try gen.writeSymbol(v_sym);
                try gen.write("| ");
                try gen.writeSymbol(v_sym);
                try gen.write(")\n");
            } else {
                const a_sym = syms.fresh(.value);
                const b_sym = syms.fresh(.value);
                try gen.write("dbg (|");
                try gen.writeSymbol(a_sym);
                try gen.write(", ");
                try gen.writeSymbol(b_sym);
                try gen.write("| (");
                try gen.writeSymbol(a_sym);
                try gen.write(", ");
                try gen.writeSymbol(b_sym);
                try gen.write("))\n");
            }
        },
        2 => {
            if (ctx.arity > 0) {
                const idx = reader.intRangeLessThan(usize, 0, ctx.arity);
                const cap_sym = ctx.args[idx];
                const cap_typ = ctx.arg_types[idx];
                const p_sym = syms.fresh(.value);
                try gen.writeIndent(2);
                try gen.write("dbg (|");
                try gen.writeSymbol(p_sym);
                try gen.write("| (");
                try Patterns.writeBindingSymbol(&gen.types, gen.currentOutput(), gen.allocator, cap_sym, cap_typ);
                try gen.write(", ");
                try gen.writeSymbol(p_sym);
                try gen.write("))\n");
            } else {
                const v_sym = syms.fresh(.value);
                try gen.writeIndent(2);
                try gen.write("dbg (|");
                try gen.writeSymbol(v_sym);
                try gen.write("| ");
                try gen.writeSymbol(v_sym);
                try gen.write(")\n");
            }
        },
        else => unreachable,
    }
}

/// Inside a function returning `Try(ok, err)`, emit `?` propagation statements.
/// When `err` is a structural tag union with >= 2 variants, emit two sub-`Try`
/// expressions with *differing* error tag rows (`[E0]` and `[E1]`) that widen
/// via `?` into the enclosing function's error union!
fn emitTryQuestionStmts(
    gen: anytype,
    result_type: TypeId,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!ExprContext {
    const tr = gen.types.get(result_type).try_type;
    var next_ctx = ctx;

    // Check if `tr.err` is a structural tag union with >= 2 inhabited variants
    // so we can exercise differing error rows widening via `?`.
    if (gen.types.get(tr.err) == .tag_union) {
        const tu = gen.types.get(tr.err).tag_union;
        if (tu.tags.len >= 2 and !gen.types.containsTypeVar(tr.err)) {
            const v0 = gen.types.tags.items[tu.tags.start];
            const v1 = gen.types.tags.items[tu.tags.start + 1];
            const sub_ok0 = gen.pickConcreteLocalType(reader);
            const sub_ok1 = gen.pickConcreteLocalType(reader);

            // Sub-Try 0: error row has only variant 0 (unannotated lambda -> open row `[E0, ..]`)
            const fn0 = syms.fresh(.value);
            const out0 = syms.fresh(.value);
            try gen.writeIndent(2);
            try gen.writeSymbol(fn0);
            try gen.write(" = |{}| if ");
            try gen.genExpr(gen.types.bool_id, next_ctx, 0, visible_methods, reader, syms);
            try gen.write(" Ok(");
            try gen.writeTypedExpr(sub_ok0, next_ctx, fuel, visible_methods, reader, syms);
            try gen.write(") else Err(");
            try writeTagVariantExpr(gen, v0, next_ctx, fuel, visible_methods, reader, syms);
            try gen.write(")\n");

            try gen.writeIndent(2);
            try Patterns.writeBindingSymbol(&gen.types, gen.currentOutput(), gen.allocator, out0, sub_ok0);
            try gen.write(" = ");
            try gen.writeSymbol(fn0);
            try gen.write("({})?\n");
            next_ctx = next_ctx.extend(out0, sub_ok0);

            // Sub-Try 1: error row has only variant 1 (widens alongside variant 0!)
            const fn1 = syms.fresh(.value);
            const out1 = syms.fresh(.value);
            try gen.writeIndent(2);
            try gen.writeSymbol(fn1);
            try gen.write(" = |{}| if ");
            try gen.genExpr(gen.types.bool_id, next_ctx, 0, visible_methods, reader, syms);
            try gen.write(" Ok(");
            try gen.writeTypedExpr(sub_ok1, next_ctx, fuel, visible_methods, reader, syms);
            try gen.write(") else Err(");
            try writeTagVariantExpr(gen, v1, next_ctx, fuel, visible_methods, reader, syms);
            try gen.write(")\n");

            try gen.writeIndent(2);
            try Patterns.writeBindingSymbol(&gen.types, gen.currentOutput(), gen.allocator, out1, sub_ok1);
            try gen.write(" = ");
            try gen.writeSymbol(fn1);
            try gen.write("({})?\n");
            return next_ctx.extend(out1, sub_ok1);
        }
    }

    // Standard `?` on a `Try(sub_ok, tr.err)` expression.
    if (!gen.types.isInhabited(tr.err, next_ctx)) return next_ctx;
    const sub_ok = gen.pickConcreteLocalType(reader);
    const sub_try = try gen.types.makeTry(sub_ok, tr.err);
    const tmp = syms.fresh(.value);
    const unwrapped = syms.fresh(.value);

    if (!gen.types.containsOpenRow(sub_try)) {
        try gen.writeIndent(2);
        try gen.writeSymbol(tmp);
        try gen.write(" : ");
        try gen.writeType(sub_try);
        try gen.write("\n");
    }
    try gen.writeIndent(2);
    try gen.writeSymbol(tmp);
    try gen.write(" = ");
    try gen.genExpr(sub_try, next_ctx, fuel, visible_methods, reader, syms);
    try gen.write("\n");

    try gen.writeIndent(2);
    try Patterns.writeBindingSymbol(&gen.types, gen.currentOutput(), gen.allocator, unwrapped, sub_ok);
    try gen.write(" = ");
    try gen.writeSymbol(tmp);
    try gen.write("?\n");

    return next_ctx.extend(unwrapped, sub_ok);
}

fn writeTagVariantExpr(
    gen: anytype,
    variant: Types.TagVariant,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    try gen.writeSymbol(variant.name);
    if (variant.payloads.len > 0) {
        try gen.write("(");
        for (0..variant.payloads.len) |pi| {
            if (pi > 0) try gen.write(", ");
            const ptyp = gen.types.types.items[variant.payloads.start + pi];
            try gen.writeTypedExpr(ptyp, ctx, fuel, visible_methods, reader, syms);
        }
        try gen.write(")");
    }
}

/// Emit a guaranteed-passing top-level `expect` (or `expect!` when
/// `allow_effectful_expects` is enabled) statement at module top level.
pub fn writeTopLevelExpect(
    gen: anytype,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    const use_bang = gen.allow_effectful_expects and !gen.eval_safe and reader.boolean();
    if (use_bang) {
        if (gen.chooseEffectfulMethod(visible_methods, reader)) |method| {
            if (reader.boolean()) {
                const inst = try gen.instantiateForDirectCall(method, reader);
                const tmp = syms.fresh(.value);
                try gen.write("expect! {\n");
                if (!gen.types.containsOpenRow(inst.result_type)) {
                    try gen.writeIndent(1);
                    try Patterns.writeBindingSymbol(&gen.types, gen.currentOutput(), gen.allocator, tmp, inst.result_type);
                    try gen.write(" : ");
                    try gen.writeType(inst.result_type);
                    try gen.write("\n");
                }
                try gen.writeIndent(1);
                try Patterns.writeBindingSymbol(&gen.types, gen.currentOutput(), gen.allocator, tmp, inst.result_type);
                try gen.write(" = ");
                try gen.writeAssociatedCallWithTypes(
                    method,
                    inst.param_types[0..method.arity],
                    gen.module_values.withEffectful(true),
                    1,
                    visible_methods,
                    reader,
                    syms,
                );
                try gen.write("\n");
                try gen.writeIndent(1);
                if (gen.types.isEq(inst.result_type)) {
                    try Patterns.writeBindingSymbol(&gen.types, gen.currentOutput(), gen.allocator, tmp, inst.result_type);
                    try gen.write(" == ");
                    try Patterns.writeBindingSymbol(&gen.types, gen.currentOutput(), gen.allocator, tmp, inst.result_type);
                } else {
                    try gen.write("True");
                }
                try gen.write("\n}\n");
                return;
            }
        }
    }

    const kw = if (use_bang) "expect! " else "expect ";
    switch (reader.intRangeAtMost(u8, 0, 2)) {
        0 => {
            // Reflexive equality on an arbitrary concrete `isEq` type from the module pool!
            const eq_type = gen.pickEqPoolType(gen.current_module, reader);
            const tmp = syms.fresh(.value);
            try gen.write(kw);
            try gen.write("{\n");
            try gen.writeIndent(1);
            try gen.writeSymbol(tmp);
            try gen.write(" : ");
            try gen.writeType(eq_type);
            try gen.write("\n");
            try gen.writeIndent(1);
            try gen.writeSymbol(tmp);
            try gen.write(" = ");
            try gen.genExpr(eq_type, gen.module_values.pure(), 1, visible_methods, reader, syms);
            try gen.write("\n");
            try gen.writeIndent(1);
            try gen.writeSymbol(tmp);
            try gen.write(" == ");
            try gen.writeSymbol(tmp);
            try gen.write("\n}\n");
        },
        1 => {
            // List length check on a small constructed list.
            const elem_type = gen.pickConcreteLocalType(reader);
            try gen.write(kw);
            try gen.write("List.len([");
            try gen.writeTypedExpr(elem_type, gen.module_values.pure(), 0, visible_methods, reader, syms);
            try gen.write(", ");
            try gen.writeTypedExpr(elem_type, gen.module_values.pure(), 0, visible_methods, reader, syms);
            try gen.write("]) == 2.U64\n");
        },
        2 => {
            try gen.write(kw);
            try gen.write("True\n");
        },
        else => unreachable,
    }
}

//! Syntax-level Roc module generator for the formatter and checker fuzzers.
//!
//! Generated modules parse without diagnostics but need not type check, so
//! every header, statement, type annotation, pattern, and expression form can
//! nest inside any other. Userspace Roc identifiers come from `fresh`, using
//! the same naming scheme as `TypedCodeGenerator`.
//!
//! A reference usually names something the module declares, so checking
//! resolves names instead of stopping at undeclared ones. The generator keeps
//! a pool per kind of name: the values bound in each scope (by declarations,
//! `var`, patterns, lambda arguments, imports and platform requirements, each
//! written as it was bound: `x`, `x!` or `$x`), the type variables of the
//! annotation being written, the module's types, tags and record fields, and
//! the associated values of its nominal types. Names the header exposes or
//! provides, and names annotated without a definition yet, wait in a pending
//! pool of their scope, where a later declaration can define them. So do
//! values and types referenced before anything declares them, which a later
//! top-level declaration can define, since top-level declarations can refer
//! to each other in any order. After its statements, a module declares three
//! in four of the names still waiting, in up to three rounds. Each reference
//! draws from the matching pool, or one time in four is a fresh name, which
//! stays undeclared unless a later declaration defines it.

const std = @import("std");
const FuzzReader = @import("FuzzReader.zig");
const TypedCodeGenerator = @import("TypedCodeGenerator.zig");

const Self = @This();

const Symbol = TypedCodeGenerator.Symbol;
const SymbolKind = TypedCodeGenerator.SymbolKind;

const max_depth = 4;

/// The version a generated header's `roc` entry pins. It is an old nightly, so
/// formatting as any newer nightly compiler upgrades it.
pub const roc_pin = "nightly-2026-July-30-aaaaaaa";

allocator: std.mem.Allocator,
reader: *FuzzReader,
output: std.ArrayList(u8),
next_id: u32,
indent: usize,
/// Whether the header already has its `roc` entry; a second is an error.
roc_pinned: bool,

/// Value bindings in scope, innermost last.
values: std.ArrayList(Binding),
/// Values exposed, provided or annotated but not yet defined, innermost
/// scope last. A declaration in the same scope can define one.
pending_values: std.ArrayList(Binding),
/// Values referenced before any declaration bound them, which a later
/// top-level declaration can define (top-level declarations can refer to
/// each other in any order).
forward: std.ArrayList(Binding),
/// Types exposed or referenced that no declaration has defined yet.
pending_types: std.ArrayList(Symbol),
/// Type variables of the declaration or annotation being written.
type_vars: std.ArrayList(Symbol),
/// Types the module declares or imports.
types: std.ArrayList(Symbol),
/// Tags of the module's tag union annotations.
tags: std.ArrayList(Symbol),
/// Fields of the module's record annotations and record expressions.
fields: std.ArrayList(Symbol),
/// Values declared in a nominal type's associated block, referenced as
/// `Owner.name`.
associated: std.ArrayList(Associated),
/// The nominal type whose associated block is being written.
owner: ?Symbol,
/// Whether a type declaration is being written, whose only type variables
/// are its parameters.
in_type_decl: bool,
/// Where the innermost scope's values, pending values and type variables
/// start.
scope: Scope,
/// How many scopes are open; zero at the top level.
scope_depth: u32,

/// How a value binding is written wherever it is referenced.
const Style = enum { plain, effectful, mutable };
const StyleSet = std.enums.EnumSet(Style);

const Binding = struct { symbol: Symbol, style: Style };
const Associated = struct { owner: Symbol, binding: Binding };

const Scope = struct { values: usize, pending_values: usize, type_vars: usize };
const top_scope: Scope = .{ .values = 0, .pending_values = 0, .type_vars = 0 };

const any_style = StyleSet.full;
/// Where a `!` suffix could change how the name parses.
const not_effectful = StyleSet.initMany(&[_]Style{ .plain, .mutable });
/// Where the name is called or used as a method.
const callable = StyleSet.initMany(&[_]Style{ .plain, .effectful });

pub fn init(allocator: std.mem.Allocator, reader: *FuzzReader) Self {
    return .{
        .allocator = allocator,
        .reader = reader,
        .output = .empty,
        .next_id = 0,
        .indent = 0,
        .roc_pinned = false,
        .values = .empty,
        .pending_values = .empty,
        .forward = .empty,
        .pending_types = .empty,
        .type_vars = .empty,
        .types = .empty,
        .tags = .empty,
        .fields = .empty,
        .associated = .empty,
        .owner = null,
        .in_type_decl = false,
        .scope = top_scope,
        .scope_depth = 0,
    };
}

pub fn deinit(self: *Self) void {
    self.output.deinit(self.allocator);
    self.values.deinit(self.allocator);
    self.pending_values.deinit(self.allocator);
    self.forward.deinit(self.allocator);
    self.pending_types.deinit(self.allocator);
    self.type_vars.deinit(self.allocator);
    self.types.deinit(self.allocator);
    self.tags.deinit(self.allocator);
    self.fields.deinit(self.allocator);
    self.associated.deinit(self.allocator);
}

pub fn getOutput(self: *const Self) []const u8 {
    return self.output.items;
}

pub fn generateModule(self: *Self) std.mem.Allocator.Error!void {
    self.output.clearRetainingCapacity();
    self.next_id = 0;
    self.indent = 0;
    self.roc_pinned = false;
    self.values.clearRetainingCapacity();
    self.pending_values.clearRetainingCapacity();
    self.forward.clearRetainingCapacity();
    self.pending_types.clearRetainingCapacity();
    self.type_vars.clearRetainingCapacity();
    self.types.clearRetainingCapacity();
    self.tags.clearRetainingCapacity();
    self.fields.clearRetainingCapacity();
    self.associated.clearRetainingCapacity();
    self.owner = null;
    self.in_type_decl = false;
    self.scope = top_scope;
    self.scope_depth = 0;

    try self.writeHeader();
    if (self.choose(16) == 1) {
        try self.write(if (self.reader.boolean()) "# " else "## ");
        try self.writeStringChars();
        try self.write("\n");
    }
    const statement_count = self.reader.intRangeAtMost(u8, 1, 6);
    for (0..statement_count) |_| {
        try self.writeTopLevelStatement(self.chooseDepth());
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        try self.write("\n");
    }
    try self.writeUndefined();
}

/// Declares, at the top level, the names the statements left undefined:
/// values and types they referenced before anything declared them, and
/// values the header exposed or the module annotated. One name in four stays
/// undefined. The declarations' own references can leave further names
/// undefined, which up to two more rounds declare in turn.
fn writeUndefined(self: *Self) std.mem.Allocator.Error!void {
    for (0..3) |_| {
        if (self.forward.items.len == 0 and self.pending_values.items.len == 0 and self.pending_types.items.len == 0) return;
        try self.writeUndefinedRound();
    }
}

fn writeUndefinedRound(self: *Self) std.mem.Allocator.Error!void {
    var values: std.ArrayList(Binding) = .empty;
    defer values.deinit(self.allocator);
    try values.appendSlice(self.allocator, self.forward.items);
    try values.appendSlice(self.allocator, self.pending_values.items);
    self.forward.clearRetainingCapacity();
    self.pending_values.clearRetainingCapacity();
    var types: std.ArrayList(Symbol) = .empty;
    defer types.deinit(self.allocator);
    try types.appendSlice(self.allocator, self.pending_types.items);
    self.pending_types.clearRetainingCapacity();

    for (types.items) |name| {
        if (self.choose(4) == 3) continue;
        try self.types.append(self.allocator, name);
        try self.writeSymbol(name);
        try self.writeTypeDeclBody(name, self.chooseDepth());
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        try self.write("\n");
    }
    for (values.items) |binding| {
        if (self.choose(4) == 3) continue;
        const bound_start = self.values.items.len;
        try self.values.append(self.allocator, binding);
        try self.writeBinding(binding);
        try self.writeDeclBody(bound_start, self.chooseDepth());
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        try self.write("\n");
    }
}

fn chooseDepth(self: *Self) u8 {
    return self.reader.intRangeAtMost(u8, 1, max_depth);
}

fn choose(self: *Self, count: u8) u8 {
    return self.reader.intRangeLessThan(u8, 0, count);
}

/// Emit an optional inline comment (` # ...` or ` ## ...`) immediately before
/// a mandatory newline (`\n` or `writeNewline()`). Triggered only on a
/// non-zero choice so exhausted `FuzzReader` input does not spam comments.
fn maybeCommentSuffix(self: *Self) std.mem.Allocator.Error!void {
    if (self.choose(16) != 1) return;
    try self.write(if (self.reader.boolean()) " # " else " ## ");
    try self.writeStringChars();
}

/// Emit an optional standalone comment line (`\n<indent># ...` or `## ...`)
/// immediately before a mandatory newline (`\n` or `writeNewline()`).
fn maybeCommentLine(self: *Self) std.mem.Allocator.Error!void {
    if (self.choose(16) != 1) return;
    try self.writeNewline();
    try self.write(if (self.reader.boolean()) "# " else "## ");
    try self.writeStringChars();
}

// Headers

fn writeHeader(self: *Self) std.mem.Allocator.Error!void {
    switch (self.choose(6)) {
        0 => {},
        1 => {
            try self.write("module ");
            try self.writeExposedList();
            try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.write("\n\n");
        },
        2 => {
            try self.write("app ");
            try self.writeExposedList();
            const multiline = self.choose(6) == 1;
            if (multiline) {
                try self.write(" {");
                self.indent += 1;
                try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                try self.writeNewline();
            } else {
                try self.write(" { ");
            }
            try self.writeSymbol(self.fresh(.package));
            try self.write(": platform ");
            try self.writePlainString();
            if (self.reader.boolean()) {
                try self.write(",");
                if (multiline) {
                    try self.maybeCommentSuffix();
                    try self.maybeCommentLine();
                    try self.writeNewline();
                } else {
                    try self.write(" ");
                }
                try self.writePackageEntry();
            }
            if (multiline) {
                try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                self.indent -= 1;
                try self.writeNewline();
                try self.write("}");
            } else {
                try self.write(" }");
            }
            try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.write("\n\n");
        },
        3 => {
            try self.write("package ");
            try self.writeExposedList();
            try self.write(" {");
            try self.writePackageEntries();
            try self.write("}");
            try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.write("\n\n");
        },
        4 => {
            try self.write("hosted ");
            try self.writeExposedList();
            try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.write("\n\n");
        },
        5 => try self.writePlatformHeader(),
        else => unreachable,
    }
}

fn writeExposedList(self: *Self) std.mem.Allocator.Error!void {
    try self.write("[");
    const count = self.choose(4);
    const multiline = self.choose(6) == 1;
    if (multiline) {
        self.indent += 1;
        try self.maybeCommentSuffix();
    }
    for (0..count) |index| {
        if (index != 0) try self.write(",");
        if (multiline) {
            if (index != 0) try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.writeNewline();
        } else if (index != 0) {
            try self.write(" ");
        }
        switch (self.choose(5)) {
            0 => try self.writeBinding(try self.expose(.value, .plain)),
            1 => try self.writeBinding(try self.expose(.function, .effectful)),
            2 => try self.writeSymbol(try self.exposeType()),
            3 => {
                try self.writeSymbol(try self.exposeType());
                try self.write(" as ");
                try self.writeSymbol(self.fresh(.type));
            },
            4 => {
                try self.writeSymbol(try self.exposeType());
                try self.write(".*");
            },
            else => unreachable,
        }
    }
    try self.writeTrailingComma(count);
    if (multiline) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        self.indent -= 1;
        try self.writeNewline();
    }
    try self.write("]");
}

fn writePackageEntries(self: *Self) std.mem.Allocator.Error!void {
    const count = self.choose(3);
    const multiline = self.choose(6) == 1;
    if (multiline) {
        self.indent += 1;
        try self.maybeCommentSuffix();
    }
    for (0..count) |index| {
        if (index != 0) try self.write(",");
        if (multiline) {
            if (index != 0) try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.writeNewline();
        } else {
            try self.write(" ");
        }
        try self.writePackageEntry();
    }
    try self.writeTrailingComma(count);
    if (multiline) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        self.indent -= 1;
        try self.writeNewline();
    } else if (count != 0) {
        try self.write(" ");
    }
}

fn writePackageEntry(self: *Self) std.mem.Allocator.Error!void {
    if (!self.roc_pinned and self.choose(3) == 0) {
        self.roc_pinned = true;
        try self.write("roc: \"" ++ roc_pin ++ "\"");
        return;
    }
    try self.writeSymbol(self.fresh(.package));
    try self.write(": ");
    try self.writePlainString();
}

fn writePlatformHeader(self: *Self) std.mem.Allocator.Error!void {
    try self.write("platform ");
    try self.writePlainString();
    try self.maybeCommentSuffix();
    try self.maybeCommentLine();
    try self.write("\n    requires {");
    const multiline_requires = self.choose(6) == 1;
    if (multiline_requires) {
        self.indent += 2;
        try self.maybeCommentSuffix();
    }
    // A requires entry's function type can take comma-separated arguments,
    // so a second entry would parse as another argument.
    const requires_count = self.choose(2);
    for (0..requires_count) |_| {
        if (multiline_requires) {
            try self.maybeCommentLine();
            try self.writeNewline();
        } else {
            try self.write(" ");
        }
        if (self.reader.boolean()) {
            try self.write("[");
            const rigid_count = self.reader.intRangeAtMost(u8, 1, 2);
            for (0..rigid_count) |rigid_index| {
                if (rigid_index != 0) try self.write(", ");
                try self.writeSymbol(try self.declareType());
                try self.write(" : ");
                try self.writeSymbol(try self.typeVar());
            }
            try self.write("] for ");
        }
        try self.writeBinding(try self.bind(.value, .plain));
        try self.write(" : ");
        try self.writeTypeAnno(2, .top);
    }
    if (multiline_requires) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        self.indent -= 1;
        try self.writeNewline();
        self.indent -= 1;
    } else if (requires_count != 0) {
        try self.write(" ");
    }
    try self.write("}");
    try self.maybeCommentSuffix();
    try self.maybeCommentLine();
    try self.write("\n    exposes ");
    self.indent += 1;
    try self.writeExposedList();
    self.indent -= 1;
    try self.maybeCommentSuffix();
    try self.maybeCommentLine();
    try self.write("\n    packages {");
    self.indent += 1;
    try self.writePackageEntries();
    self.indent -= 1;
    try self.write("}");
    try self.maybeCommentSuffix();
    try self.maybeCommentLine();
    try self.write("\n    provides ");
    self.indent += 1;
    try self.writeSymbolMap();
    self.indent -= 1;
    if (self.reader.boolean()) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        try self.write("\n    hosted ");
        self.indent += 1;
        try self.writeSymbolMap();
        self.indent -= 1;
    }
    if (self.reader.boolean()) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        try self.write("\n    targets: {");
        const multiline_targets = self.choose(6) == 1;
        self.indent += 1;
        if (multiline_targets) {
            self.indent += 1;
            try self.maybeCommentSuffix();
        }
        const target_count = self.choose(3);
        for (0..target_count) |index| {
            if (index != 0) try self.write(",");
            if (multiline_targets) {
                if (index != 0) try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                try self.writeNewline();
            } else {
                try self.write(" ");
            }
            try self.writeTargetEntry(index);
        }
        try self.writeTrailingComma(target_count);
        if (multiline_targets) {
            try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            self.indent -= 1;
            try self.writeNewline();
            self.indent -= 1;
        } else {
            self.indent -= 1;
            if (target_count != 0) try self.write(" ");
        }
        try self.write("}");
    }
    try self.maybeCommentSuffix();
    try self.maybeCommentLine();
    try self.write("\n\n");
}

fn writeSymbolMap(self: *Self) std.mem.Allocator.Error!void {
    try self.write("{");
    const count = self.choose(3);
    const multiline = self.choose(6) == 1;
    if (multiline) {
        self.indent += 1;
        try self.maybeCommentSuffix();
    }
    for (0..count) |index| {
        if (index != 0) try self.write(",");
        if (multiline) {
            if (index != 0) try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.writeNewline();
        } else {
            try self.write(" ");
        }
        try self.writePlainString();
        try self.write(": ");
        if (self.reader.boolean()) {
            try self.writeSymbol(try self.typeRef());
            try self.write(".");
        }
        try self.writeBinding(try self.expectValue(.value, .plain));
    }
    try self.writeTrailingComma(count);
    if (multiline) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        self.indent -= 1;
        try self.writeNewline();
    } else if (count != 0) {
        try self.write(" ");
    }
    try self.write("}");
}

fn writeTargetEntry(self: *Self, index: usize) std.mem.Allocator.Error!void {
    if (index == 0 and self.reader.boolean()) {
        try self.write("inputs_dir: ");
        try self.writePlainString();
        return;
    }
    const target_names = [_][]const u8{ "x64musl", "arm64mac", "wasm32" };
    try self.write(target_names[self.choose(target_names.len)]);
    try self.write(": {");
    const entry_count = self.choose(3);
    const multiline = self.choose(6) == 1;
    if (multiline) {
        self.indent += 1;
        try self.maybeCommentSuffix();
    }
    for (0..entry_count) |entry_index| {
        if (entry_index != 0) try self.write(",");
        if (multiline) {
            if (entry_index != 0) try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.writeNewline();
        } else {
            try self.write(" ");
        }
        if (entry_index == 0) {
            try self.write("inputs: [");
            const input_count = self.choose(3);
            const multiline_inputs = self.choose(6) == 1;
            if (multiline_inputs) {
                self.indent += 1;
                try self.maybeCommentSuffix();
            }
            for (0..input_count) |input_index| {
                if (input_index != 0) try self.write(",");
                if (multiline_inputs) {
                    if (input_index != 0) try self.maybeCommentSuffix();
                    try self.maybeCommentLine();
                    try self.writeNewline();
                } else if (input_index != 0) {
                    try self.write(" ");
                }
                if (self.reader.boolean()) {
                    try self.writePlainString();
                } else {
                    try self.write("app");
                }
            }
            if (multiline_inputs) {
                try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                self.indent -= 1;
                try self.writeNewline();
            }
            try self.write("]");
        } else {
            try self.writeSymbol(self.fresh(.field));
            try self.write(": ");
            try self.writeTargetConfigValue(2);
        }
    }
    try self.writeTrailingComma(entry_count);
    if (multiline) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        self.indent -= 1;
        try self.writeNewline();
    } else if (entry_count != 0) {
        try self.write(" ");
    }
    try self.write("}");
}

fn writeTargetConfigValue(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    switch (self.choose(if (depth == 0) 4 else 5)) {
        0 => try self.writeIntLiteral(),
        1 => try self.writePlainString(),
        2 => try self.writeSymbol(self.tagRef()),
        3 => try self.writeBinding(try self.valueRef(not_effectful, .plain)),
        4 => {
            try self.write("[");
            const count = self.choose(3);
            const multiline = self.choose(6) == 1;
            if (multiline) {
                self.indent += 1;
                try self.maybeCommentSuffix();
            }
            for (0..count) |index| {
                if (index != 0) try self.write(",");
                if (multiline) {
                    if (index != 0) try self.maybeCommentSuffix();
                    try self.maybeCommentLine();
                    try self.writeNewline();
                } else if (index != 0) {
                    try self.write(" ");
                }
                try self.writeTargetConfigValue(depth - 1);
            }
            if (multiline) {
                try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                self.indent -= 1;
                try self.writeNewline();
            }
            try self.write("]");
        },
        else => unreachable,
    }
}

// Statements

fn writeTopLevelStatement(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    switch (self.choose(8)) {
        0 => try self.writeImport(),
        1 => try self.writeTypeDecl(depth),
        2 => try self.writeWhereAlias(depth),
        3 => try self.writeTypeAnnoStatement(depth),
        4 => {
            try self.write(if (self.reader.boolean()) "expect! " else "expect ");
            try self.writeExpr(depth);
        },
        else => try self.writeDecl(depth),
    }
}

fn writeImport(self: *Self) std.mem.Allocator.Error!void {
    try self.write("import ");
    if (self.choose(4) == 0) {
        try self.writePlainString();
        try self.write(" as ");
        try self.writeBinding(try self.bind(.value, .plain));
        try self.write(if (self.reader.boolean()) " : Str" else " : List(U8)");
        return;
    }
    if (self.reader.boolean()) {
        try self.writeSymbol(self.fresh(.package));
        try self.write(".");
    }
    // The module's name, or its alias, qualifies what it exposes.
    var module_name = self.fresh(.type);
    try self.writeSymbol(module_name);
    if (self.reader.boolean()) {
        try self.write(".");
        module_name = self.fresh(.type);
        try self.writeSymbol(module_name);
    }
    if (self.reader.boolean()) {
        try self.write(" as ");
        module_name = self.fresh(.type);
        try self.writeSymbol(module_name);
    }
    try self.types.append(self.allocator, module_name);
    if (self.reader.boolean()) {
        try self.write(" exposing [");
        const count = self.reader.intRangeAtMost(u8, 1, 3);
        const multiline = self.choose(6) == 1;
        if (multiline) {
            self.indent += 1;
            try self.maybeCommentSuffix();
        }
        for (0..count) |index| {
            if (index != 0) try self.write(",");
            if (multiline) {
                if (index != 0) try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                try self.writeNewline();
            } else if (index != 0) {
                try self.write(" ");
            }
            switch (self.choose(3)) {
                0 => try self.writeBinding(try self.bind(.value, .plain)),
                1 => try self.writeSymbol(try self.declareType()),
                2 => {
                    try self.writeSymbol(self.fresh(.type));
                    try self.write(" as ");
                    try self.writeSymbol(try self.declareType());
                },
                else => unreachable,
            }
        }
        try self.writeTrailingComma(count);
        if (multiline) {
            try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            self.indent -= 1;
            try self.writeNewline();
        }
        try self.write("]");
    }
}

/// The type is declared before its body is written, so the body and later
/// statements can refer to it. Only a top-level declaration joins the
/// module's types; a nested one is named through its owner.
fn writeTypeDecl(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    const name = if (self.scope_depth == 0) try self.defineType() else self.fresh(.type);
    try self.writeSymbol(name);
    try self.writeTypeDeclBody(name, depth);
}

/// Everything in the declaration of `name` after the name.
fn writeTypeDeclBody(self: *Self, name: Symbol, depth: u8) std.mem.Allocator.Error!void {
    const outer_in_type_decl = self.in_type_decl;
    self.in_type_decl = true;
    defer self.in_type_decl = outer_in_type_decl;
    const type_vars_start = self.type_vars.items.len;
    defer self.type_vars.shrinkRetainingCapacity(type_vars_start);
    if (self.choose(4) != 3) {
        try self.write("(");
        const count = self.choose(3);
        for (0..count) |index| {
            if (index != 0) try self.write(", ");
            const param = self.fresh(.value);
            try self.type_vars.append(self.allocator, param);
            try self.writeSymbol(param);
        }
        try self.writeTrailingComma(count);
        try self.write(")");
    }
    const kind = self.choose(3);
    try self.write(switch (kind) {
        0 => " : ",
        1 => " := ",
        2 => " :: ",
        else => unreachable,
    });
    if (kind != 0 and self.reader.boolean()) {
        if (self.reader.boolean()) try self.writeTagUnionAnno(depth) else try self.writeRecordAnno(depth);
        if (self.choose(4) == 0) {
            try self.write(" ");
            try self.writeWhereClause(try self.typeVar(), depth);
        }
        try self.write(".{");
        const outer_owner = self.owner;
        self.owner = name;
        defer self.owner = outer_owner;
        // The block's annotations introduce type variables of their own.
        self.in_type_decl = false;
        try self.writeBlockStatements(depth, .associated);
        try self.write("}");
        return;
    }
    try self.writeTypeAnno(depth, .top);
    if (self.choose(4) == 0) {
        try self.write(" ");
        try self.writeWhereClause(try self.typeVar(), depth);
    }
}

fn writeWhereAlias(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    const type_vars_start = self.type_vars.items.len;
    defer self.type_vars.shrinkRetainingCapacity(type_vars_start);
    const receiver = try self.typeVar();
    try self.writeSymbol(receiver);
    try self.write(".");
    try self.writeSymbol(self.fresh(.type));
    try self.write(" : ");
    try self.writeWhereClause(receiver, depth);
}

fn writeWhereClause(self: *Self, receiver: Symbol, depth: u8) std.mem.Allocator.Error!void {
    try self.write("where [");
    const count = self.reader.intRangeAtMost(u8, 1, 3);
    const multiline = self.choose(6) == 1;
    if (multiline) {
        self.indent += 1;
        try self.maybeCommentSuffix();
    }
    for (0..count) |index| {
        if (index != 0) try self.write(",");
        if (multiline) {
            if (index != 0) try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.writeNewline();
        } else if (index != 0) {
            try self.write(" ");
        }
        try self.writeSymbol(receiver);
        try self.write(".");
        try self.writeSymbol(self.fresh(.function));
        try self.write(" : ");
        try self.writeTypeAnno(depth -| 1, .top);
    }
    try self.writeTrailingComma(count);
    if (multiline) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        self.indent -= 1;
        try self.writeNewline();
    }
    try self.write("]");
}

/// Annotates a name that a later declaration in the same scope can define.
fn writeTypeAnnoStatement(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    if (self.reader.boolean()) {
        try self.writeBinding(try self.expectValue(.function, .effectful));
    } else {
        try self.writeBinding(try self.expectValue(.value, .plain));
    }
    const type_vars_start = self.type_vars.items.len;
    defer self.type_vars.shrinkRetainingCapacity(type_vars_start);
    try self.write(" : ");
    try self.writeTypeAnno(depth, .top);
    if (self.choose(3) == 0) {
        try self.write(" ");
        try self.writeWhereClause(try self.typeVar(), depth);
    }
}

/// The names a declaration binds are in scope in its body only when the body
/// is a lambda, which can call itself; any other body that names them is an
/// error that a generated module would otherwise make too often.
fn writeDecl(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    const bound_start = self.values.items.len;
    try self.writeDeclPattern(depth -| 2);
    try self.writeDeclBody(bound_start, depth);
}

/// Everything in a declaration after its pattern, which bound the values
/// from `bound_start` on.
fn writeDeclBody(self: *Self, bound_start: usize, depth: u8) std.mem.Allocator.Error!void {
    try self.write(" = ");
    if (self.choose(12) == 0) {
        try self.write("...");
    } else if (depth > 0 and self.choose(3) == 0) {
        try self.writeLambda(depth);
    } else {
        var bound: std.ArrayList(Binding) = .empty;
        defer bound.deinit(self.allocator);
        try bound.appendSlice(self.allocator, self.values.items[bound_start..]);
        self.values.shrinkRetainingCapacity(bound_start);
        try self.writeExpr(depth);
        try self.values.appendSlice(self.allocator, bound.items);
    }
}

const BlockKind = enum { body, loop_body, associated };

/// Writes statements on their own lines, ending at the block's indentation
/// level so the caller can write the closing delimiter.
fn writeBlockStatements(self: *Self, depth: u8, kind: BlockKind) std.mem.Allocator.Error!void {
    const outer = self.openScope();
    defer self.closeScope(outer);
    self.indent += 1;
    try self.maybeCommentSuffix();
    try self.maybeCommentLine();
    const count: u8 = switch (kind) {
        .associated => self.choose(3),
        .body, .loop_body => self.choose(3),
    };
    for (0..count) |index| {
        try self.writeNewline();
        switch (kind) {
            .associated => switch (self.choose(3)) {
                0 => try self.writeTypeAnnoStatement(depth -| 1),
                1 => try self.writeTypeDecl(depth -| 1),
                else => try self.writeDecl(depth -| 1),
            },
            .body, .loop_body => try self.writeBodyStatement(depth -| 1, kind, index == 0),
        }
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
    }
    if (kind != .associated and count == 0) {
        // `{ v }` and `{ v.f() }` start a record, so a block that is only an
        // expression must not begin with a lowercase name.
        try self.writeNewline();
        try self.writeDecl(depth -| 1);
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
    }
    if (kind == .associated) {
        if (self.owner) |owner| {
            for (self.values.items[self.scope.values..]) |binding| {
                try self.associated.append(self.allocator, .{ .owner = owner, .binding = binding });
            }
        }
    } else {
        try self.writeNewline();
        if (kind == .loop_body and self.choose(4) == 0) {
            try self.write("break");
        } else {
            try self.writeExpr(depth -| 1);
        }
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
    }
    self.indent -= 1;
    try self.writeNewline();
}

/// The first statement of a block is never a bare expression or a type
/// annotation, both of which would make the block parse as a record.
fn writeBodyStatement(self: *Self, depth: u8, kind: BlockKind, first: bool) std.mem.Allocator.Error!void {
    switch (self.choose(if (first) 8 else 12)) {
        0 => {
            // The variable is in scope after its initializer.
            const variable: Binding = .{ .symbol = self.fresh(.value), .style = .mutable };
            try self.write("var ");
            try self.writeBinding(variable);
            try self.write(" = ");
            try self.writeExpr(depth);
            try self.values.append(self.allocator, variable);
        },
        1 => {
            try self.writeBinding(try self.mutableRef());
            try self.write(" = ");
            try self.writeExpr(depth);
        },
        2 => {
            try self.write("dbg ");
            try self.writeExpr(depth);
        },
        3 => {
            try self.write(if (self.choose(12) == 1) "expect! " else "expect ");
            try self.writeExpr(depth);
        },
        4 => {
            try self.write("return ");
            try self.writeExpr(depth);
        },
        5 => {
            try self.write("crash ");
            try self.writePlainString();
        },
        6 => try self.writeForStatement(depth),
        7 => try self.writeDecl(depth),
        8 => {
            try self.write("while ");
            try self.writeExpr(depth);
            try self.write(" {");
            try self.writeBlockStatements(depth, .loop_body);
            try self.write("}");
        },
        9 => try self.writeTypeAnnoStatement(depth),
        10 => {
            try self.write("if ");
            try self.writeExpr(depth);
            try self.write(" {");
            try self.writeBlockStatements(depth, kind);
            try self.write("}");
        },
        11 => if (kind == .loop_body) try self.write("break") else try self.writeExpr(depth),
        else => unreachable,
    }
}

fn writeForStatement(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    const outer = self.openScope();
    defer self.closeScope(outer);
    try self.write(if (self.reader.boolean()) "for " else "for! ");
    try self.writeDeclPattern(depth -| 2);
    try self.write(" in ");
    try self.writeExpr(depth);
    try self.write(" {");
    try self.writeBlockStatements(depth, .loop_body);
    try self.write("}");
}

// Type annotations

const AnnoPosition = enum {
    /// A position where an unparenthesized function type is allowed.
    top,
    /// A function argument, tuple element, or type application argument.
    nested,
};

fn writeTypeAnno(self: *Self, depth: u8, position: AnnoPosition) std.mem.Allocator.Error!void {
    if (depth == 0) {
        try self.writeLeafTypeAnno();
        return;
    }
    switch (self.choose(8)) {
        0 => try self.writeLeafTypeAnno(),
        1 => {
            try self.writeTypeName();
            try self.write("(");
            const count = self.reader.intRangeAtMost(u8, 1, 3);
            const multiline = self.choose(6) == 1;
            if (multiline) {
                self.indent += 1;
                try self.maybeCommentSuffix();
            }
            for (0..count) |index| {
                if (index != 0) try self.write(",");
                if (multiline) {
                    if (index != 0) try self.maybeCommentSuffix();
                    try self.maybeCommentLine();
                    try self.writeNewline();
                } else if (index != 0) {
                    try self.write(" ");
                }
                try self.writeTypeAnno(depth - 1, .nested);
            }
            try self.writeTrailingComma(count);
            if (multiline) {
                try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                self.indent -= 1;
                try self.writeNewline();
            }
            try self.write(")");
        },
        2 => try self.writeTagUnionAnno(depth),
        3 => try self.writeRecordAnno(depth),
        4 => {
            try self.write("(");
            const count = self.reader.intRangeAtMost(u8, 1, 3);
            const multiline = self.choose(6) == 1;
            if (multiline) {
                self.indent += 1;
                try self.maybeCommentSuffix();
            }
            for (0..count) |index| {
                if (index != 0) try self.write(",");
                if (multiline) {
                    if (index != 0) try self.maybeCommentSuffix();
                    try self.maybeCommentLine();
                    try self.writeNewline();
                } else if (index != 0) {
                    try self.write(" ");
                }
                try self.writeTypeAnno(depth - 1, .nested);
            }
            if (count == 1) try self.write(",") else try self.writeTrailingComma(count);
            if (multiline) {
                try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                self.indent -= 1;
                try self.writeNewline();
            }
            try self.write(")");
        },
        5 => {
            try self.write("(");
            try self.writeTypeAnno(depth - 1, .top);
            try self.write(")");
        },
        else => {
            if (position == .nested) try self.write("(");
            const count = self.choose(3);
            for (0..count) |index| {
                if (index != 0) try self.write(", ");
                try self.writeTypeAnno(depth - 1, .nested);
            }
            if (count == 0) try self.write("()");
            try self.write(if (self.reader.boolean()) " -> " else " => ");
            try self.writeTypeAnno(depth - 1, .nested);
            if (position == .nested) try self.write(")");
        },
    }
}

fn writeLeafTypeAnno(self: *Self) std.mem.Allocator.Error!void {
    switch (self.choose(5)) {
        0 => try self.writeTypeName(),
        1 => try self.writeSymbol(try self.typeVar()),
        2 => try self.write("_"),
        3 => {
            try self.write("_");
            try self.writeSymbol(self.fresh(.value));
        },
        4 => try self.write(builtin_types[self.choose(builtin_types.len)]),
        else => unreachable,
    }
}

const builtin_types = [_][]const u8{ "Str", "U8", "I64", "Bool", "Dec" };

fn writeTypeName(self: *Self) std.mem.Allocator.Error!void {
    if (self.choose(3) == 0) {
        try self.writeSymbol(try self.typeRef());
        try self.write(".");
    }
    try self.writeSymbol(try self.typeRef());
}

fn writeTagUnionAnno(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    try self.write("[");
    const count = self.choose(4);
    const multiline = self.choose(6) == 1;
    if (multiline) {
        self.indent += 1;
        try self.maybeCommentSuffix();
    }
    for (0..count) |index| {
        if (index != 0) try self.write(",");
        if (multiline) {
            if (index != 0) try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.writeNewline();
        } else if (index != 0) {
            try self.write(" ");
        }
        const tag = self.fresh(.tag);
        try self.tags.append(self.allocator, tag);
        try self.writeSymbol(tag);
        if (depth > 0 and self.reader.boolean()) {
            try self.write("(");
            const arg_count = self.reader.intRangeAtMost(u8, 1, 2);
            for (0..arg_count) |arg_index| {
                if (arg_index != 0) try self.write(", ");
                try self.writeTypeAnno(depth -| 1, .nested);
            }
            try self.write(")");
        }
    }
    try self.writeAnnoExtension(count, multiline);
    if (multiline) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        self.indent -= 1;
        try self.writeNewline();
    }
    try self.write("]");
}

fn writeRecordAnno(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    try self.write("{");
    const count = self.choose(4);
    const multiline = self.choose(6) == 1;
    if (multiline) {
        self.indent += 1;
        try self.maybeCommentSuffix();
    }
    for (0..count) |index| {
        if (index != 0) try self.write(",");
        if (multiline) {
            if (index != 0) try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.writeNewline();
        } else {
            try self.write(" ");
        }
        const field = self.fresh(.field);
        try self.fields.append(self.allocator, field);
        try self.writeSymbol(field);
        try self.write(" : ");
        try self.writeTypeAnno(depth -| 1, .top);
    }
    try self.writeAnnoExtension(count, multiline);
    if (multiline) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        self.indent -= 1;
        try self.writeNewline();
    } else if (count != 0) {
        try self.write(" ");
    }
    try self.write("}");
}

fn writeAnnoExtension(self: *Self, count: usize, multiline: bool) std.mem.Allocator.Error!void {
    switch (self.choose(4)) {
        0 => {
            if (count != 0) try self.write(",");
            if (multiline) {
                if (count != 0) try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                try self.writeNewline();
            } else if (count != 0) {
                try self.write(" ");
            }
            try self.write("..");
        },
        1 => {
            if (count != 0) try self.write(",");
            if (multiline) {
                if (count != 0) try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                try self.writeNewline();
            } else if (count != 0) {
                try self.write(" ");
            }
            try self.write("..");
            try self.writeSymbol(try self.typeVar());
        },
        else => try self.writeTrailingComma(count),
    }
}

// Patterns

/// A pattern on the left of `=` or after `for`. A statement starting with a
/// tag, literal, or list parses as something other than a declaration.
fn writeDeclPattern(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    switch (self.choose(if (depth == 0) 3 else 5)) {
        0 => try self.writeBinding(try self.define(.value, .plain)),
        1 => try self.writeBinding(try self.define(.function, .effectful)),
        2 => {
            try self.write("_");
            try self.writeSymbol(self.fresh(.value));
        },
        3 => try self.writeRecordPattern(depth),
        4 => try self.writeTuplePattern(depth),
        else => unreachable,
    }
}

const PatternPosition = enum {
    /// A match branch pattern.
    branch,
    /// A lambda argument.
    arg,
};

fn writePattern(self: *Self, depth: u8, position: PatternPosition) std.mem.Allocator.Error!void {
    if (position == .branch and depth > 0 and self.choose(4) == 0) {
        const count = self.reader.intRangeAtMost(u8, 2, 3);
        const multiline = self.choose(6) == 1;
        if (multiline) self.indent += 1;
        defer if (multiline) {
            self.indent -= 1;
        };
        for (0..count) |index| {
            if (index != 0) {
                if (multiline) {
                    try self.maybeCommentSuffix();
                    try self.maybeCommentLine();
                    try self.writeNewline();
                    try self.write("| ");
                } else {
                    try self.write(" | ");
                }
            }
            try self.writePatternNoAlternatives(depth - 1);
        }
        return;
    }
    try self.writePatternNoAlternatives(depth);
    if (depth > 0 and self.choose(6) == 0) {
        try self.write(" as ");
        try self.writeBinding(try self.bind(.value, .plain));
    }
}

fn writePatternNoAlternatives(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    if (depth == 0) {
        try self.writeLeafPattern();
        return;
    }
    switch (self.choose(8)) {
        0 => try self.writeLeafPattern(),
        1 => {
            try self.writeTagName();
            try self.write("(");
            const count = self.reader.intRangeAtMost(u8, 1, 3);
            const multiline = self.choose(6) == 1;
            if (multiline) {
                self.indent += 1;
                try self.maybeCommentSuffix();
            }
            for (0..count) |index| {
                if (index != 0) try self.write(",");
                if (multiline) {
                    if (index != 0) try self.maybeCommentSuffix();
                    try self.maybeCommentLine();
                    try self.writeNewline();
                } else if (index != 0) {
                    try self.write(" ");
                }
                try self.writePattern(depth - 1, .arg);
            }
            try self.writeTrailingComma(count);
            if (multiline) {
                try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                self.indent -= 1;
                try self.writeNewline();
            }
            try self.write(")");
        },
        2 => try self.writeRecordPattern(depth),
        3 => {
            try self.write("[");
            const count = self.choose(4);
            const multiline = self.choose(6) == 1;
            if (multiline) {
                self.indent += 1;
                try self.maybeCommentSuffix();
            }
            const rest_index = if (count != 0 and self.reader.boolean()) self.choose(@intCast(count)) else count;
            for (0..count) |index| {
                if (index != 0) try self.write(",");
                if (multiline) {
                    if (index != 0) try self.maybeCommentSuffix();
                    try self.maybeCommentLine();
                    try self.writeNewline();
                } else if (index != 0) {
                    try self.write(" ");
                }
                if (index == rest_index) {
                    try self.write("..");
                    if (self.reader.boolean()) {
                        try self.write(" as ");
                        try self.writeBinding(try self.bind(.value, .plain));
                    }
                } else {
                    try self.writePattern(depth - 1, .arg);
                }
            }
            try self.writeTrailingComma(count);
            if (multiline) {
                try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                self.indent -= 1;
                try self.writeNewline();
            }
            try self.write("]");
        },
        4 => try self.writeTuplePattern(depth),
        5 => {
            try self.write("var ");
            try self.writeBinding(try self.bind(.value, .plain));
        },
        else => try self.writeBinding(try self.bind(.value, .plain)),
    }
}

fn writeRecordPattern(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    try self.write("{");
    const count = self.choose(4);
    const multiline = self.choose(6) == 1;
    if (multiline) {
        self.indent += 1;
        try self.maybeCommentSuffix();
    }
    for (0..count) |index| {
        if (index != 0) try self.write(",");
        if (multiline) {
            if (index != 0) try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.writeNewline();
        } else {
            try self.write(" ");
        }
        if (index + 1 == count and self.choose(3) == 0) {
            try self.write("..");
            if (self.reader.boolean()) try self.writeBinding(try self.bind(.value, .plain));
            break;
        }
        const field = self.fieldRef();
        try self.writeSymbol(field);
        if (depth > 0 and self.reader.boolean()) {
            try self.write(": ");
            try self.writePattern(depth - 1, .arg);
        } else {
            // `{ f }` binds `f`.
            try self.values.append(self.allocator, .{ .symbol = field, .style = .plain });
        }
    }
    if (multiline) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        self.indent -= 1;
        try self.writeNewline();
    } else if (count != 0) {
        try self.write(" ");
    }
    try self.write("}");
}

fn writeTuplePattern(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    try self.write("(");
    const count = self.reader.intRangeAtMost(u8, 1, 3);
    const multiline = self.choose(6) == 1;
    if (multiline) {
        self.indent += 1;
        try self.maybeCommentSuffix();
    }
    for (0..count) |index| {
        if (index != 0) try self.write(",");
        if (multiline) {
            if (index != 0) try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.writeNewline();
        } else if (index != 0) {
            try self.write(" ");
        }
        try self.writePattern(depth -| 1, .arg);
    }
    if (count == 1) try self.write(",") else try self.writeTrailingComma(count);
    if (multiline) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        self.indent -= 1;
        try self.writeNewline();
    }
    try self.write(")");
}

fn writeLeafPattern(self: *Self) std.mem.Allocator.Error!void {
    switch (self.choose(9)) {
        0 => try self.write("_"),
        1 => {
            try self.write("_");
            try self.writeSymbol(self.fresh(.value));
        },
        2 => try self.writeTagName(),
        3 => try self.writeIntLiteral(),
        4 => try self.writePlainString(),
        5 => try self.writeSingleQuote(),
        6 => try self.writeTypedInt(),
        else => try self.writeBinding(try self.bind(.value, .plain)),
    }
}

fn writeTagName(self: *Self) std.mem.Allocator.Error!void {
    if (self.choose(3) == 0) {
        try self.writeSymbol(try self.typeRef());
        try self.write(".");
    }
    try self.writeSymbol(self.tagRef());
}

// Expressions

fn writeExpr(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    if (depth == 0) {
        try self.writeLeafExpr();
        return;
    }
    switch (self.choose(20)) {
        0 => try self.writeLeafExpr(),
        1 => try self.writeLambda(depth),
        2 => try self.writeBinOp(depth),
        3 => {
            try self.write(if (self.reader.boolean()) "-" else "!");
            switch (self.choose(3)) {
                0 => try self.writeBinding(try self.valueRef(not_effectful, .plain)),
                1 => {
                    try self.writeFunctionName();
                    try self.writeCallArgs(depth);
                },
                2 => {
                    try self.write("(");
                    try self.writeExpr(depth - 1);
                    try self.write(")");
                },
                else => unreachable,
            }
        },
        4 => {
            try self.write("if ");
            try self.writeExpr(depth - 1);
            try self.write(" ");
            try self.writeExprOrBlock(depth - 1);
            try self.write(" else ");
            try self.writeExprOrBlock(depth - 1);
        },
        5 => try self.writeMatch(depth),
        6 => {
            try self.write("{");
            try self.writeBlockStatements(depth, .body);
            try self.write("}");
        },
        7 => {
            try self.write("dbg ");
            try self.writeReceiver(depth - 1);
        },
        8 => {
            try self.write("crash ");
            try self.writePlainString();
        },
        10 => {
            try self.writeMultilineString();
        },
        else => try self.writePostfixExpr(depth),
    }
}

fn writeLambda(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    const outer = self.openScope();
    defer self.closeScope(outer);
    try self.write("|");
    const count = self.choose(3);
    for (0..count) |index| {
        if (index != 0) try self.write(", ");
        try self.writePattern(depth - 1, .arg);
    }
    try self.write("| ");
    try self.writeExpr(depth - 1);
}

fn writeExprOrBlock(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    if (self.reader.boolean()) {
        try self.write("{");
        try self.writeBlockStatements(depth, .body);
        try self.write("}");
    } else {
        try self.writePostfixExpr(depth);
    }
}

const bin_ops = [_][]const u8{ "+", "-", "*", "/", "//", "%", "==", "!=", "<", "<=", ">", ">=", "and", "or", "??", "..<", "..=" };

fn writeBinOp(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    const count = self.reader.intRangeAtMost(u8, 2, 3);
    for (0..count) |index| {
        if (index != 0) {
            try self.write(" ");
            try self.write(bin_ops[self.choose(bin_ops.len)]);
            try self.write(" ");
        }
        try self.writePostfixExpr(depth - 1);
    }
}

fn writeMatch(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    try self.write("match ");
    try self.writeReceiver(depth - 1);
    try self.write(" {");
    self.indent += 1;
    try self.maybeCommentSuffix();
    try self.maybeCommentLine();
    const count = self.reader.intRangeAtMost(u8, 1, 3);
    for (0..count) |_| {
        const outer = self.openScope();
        defer self.closeScope(outer);
        try self.writeNewline();
        try self.writePattern(depth - 1, .branch);
        if (self.choose(4) == 0) {
            try self.write(" if ");
            try self.writeReceiver(depth - 1);
        }
        try self.write(" => ");
        try self.writeExpr(depth - 1);
        if (self.reader.boolean()) try self.write(",");
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
    }
    self.indent -= 1;
    try self.writeNewline();
    try self.write("}");
}

/// An expression that can be the receiver of a postfix operation or the
/// operand of an operator without parentheses.
fn writePostfixExpr(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    if (depth == 0) {
        try self.writeLeafExpr();
        return;
    }
    switch (self.choose(19)) {
        0 => try self.writeLeafExpr(),
        1 => {
            try self.write("(");
            try self.writeExpr(depth - 1);
            try self.write(")");
        },
        2 => try self.writeListExpr(depth),
        16 => {
            try self.writeReceiver(depth - 1);
            try self.write(".?");
            try self.writeSymbol(self.fieldRef());
        },
        17 => {
            try self.writeTagName();
            try self.write(".");
            try self.writeCallArgs(depth);
        },
        18 => {
            try self.writeTagName();
            try self.write(".");
            try self.writeRecordExpr(depth, false);
        },
        3 => {
            try self.write("(");
            const count = self.reader.intRangeAtMost(u8, 1, 3);
            const multiline = self.choose(6) == 1;
            if (multiline) {
                self.indent += 1;
                try self.maybeCommentSuffix();
            }
            for (0..count) |index| {
                if (index != 0) try self.write(",");
                if (multiline) {
                    if (index != 0) try self.maybeCommentSuffix();
                    try self.maybeCommentLine();
                    try self.writeNewline();
                } else if (index != 0) {
                    try self.write(" ");
                }
                if (count == 1 and self.choose(3) == 0) {
                    try self.writeMultilineString();
                } else {
                    try self.writeExpr(depth - 1);
                }
            }
            if (count == 1) try self.write(",") else try self.writeTrailingComma(count);
            if (multiline) {
                try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                self.indent -= 1;
                try self.writeNewline();
            }
            try self.write(")");
        },
        4 => try self.writeRecordExpr(depth, false),
        5 => {
            try self.writeRecordExpr(depth, true);
        },
        6 => {
            try self.write("{");
            const count = self.choose(3);
            const multiline = self.choose(6) == 1;
            if (multiline) {
                self.indent += 1;
                try self.maybeCommentSuffix();
            }
            for (0..count) |index| {
                if (index != 0) try self.write(",");
                if (multiline) {
                    if (index != 0) try self.maybeCommentSuffix();
                    try self.maybeCommentLine();
                    try self.writeNewline();
                } else {
                    try self.write(" ");
                }
                try self.writeSymbol(try self.recordField());
                try self.write(": ");
                try self.writeExpr(depth - 1);
            }
            try self.writeTrailingComma(count);
            if (multiline) {
                try self.maybeCommentSuffix();
                try self.maybeCommentLine();
                self.indent -= 1;
                try self.writeNewline();
            } else if (count != 0) {
                try self.write(" ");
            }
            try self.write("}.");
            try self.writeSymbol(try self.typeRef());
        },
        7 => {
            try self.writeTagName();
            try self.writeCallArgs(depth);
        },
        8 => {
            if (self.reader.boolean()) {
                try self.writeQualifiedRef(callable, .function);
            } else {
                try self.writeFunctionName();
            }
            try self.writeCallArgs(depth);
        },
        9 => {
            try self.writeReceiver(depth - 1);
            try self.write(".");
            try self.writeFunctionName();
            try self.writeCallArgs(depth);
        },
        10 => {
            try self.writeReceiver(depth - 1);
            try self.write(".");
            try self.writeSymbol(self.fieldRef());
        },
        11 => {
            try self.writeReceiver(depth - 1);
            try self.write(".");
            try self.writeTupleIndex();
        },
        12 => {
            try self.writeReceiver(depth - 1);
            const step_count = self.reader.intRangeAtMost(u8, 1, 3);
            const multiline = step_count > 1 and self.reader.boolean();
            if (multiline) self.indent += 1;
            defer if (multiline) {
                self.indent -= 1;
            };
            for (0..step_count) |_| {
                if (multiline) {
                    try self.maybeCommentSuffix();
                    try self.maybeCommentLine();
                    try self.writeNewline();
                    try self.write("|> ");
                } else {
                    try self.write(" |> ");
                }
                try self.writePipeTarget(depth);
            }
        },
        13 => {
            try self.writeReceiver(depth - 1);
            try self.write("?");
        },
        14 => try self.writeInterpolatedString(depth),
        15 => try self.writeQualifiedRef(StyleSet.initOne(.plain), .value),
        else => unreachable,
    }
}

fn writePipeTarget(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    switch (self.choose(5)) {
        0, 1 => {
            try self.writeFunctionName();
            try self.writeCallArgs(depth);
        },
        2 => {
            const suffix = self.choose(6);
            try self.write("(");
            // Calling `.?field` directly as `(r.?f)()` is a parse error
            // (`optional_field_access_cannot_be_called_directly`), so omit the
            // arbitrary-expr arm when a direct call suffix follows.
            const inner = self.choose(if (suffix == 4) 5 else 6);
            switch (inner) {
                0 => try self.write("break"),
                1 => try self.write("..."),
                2 => try self.writeMultilineString(),
                3 => if (suffix == 4) try self.writeFunctionName() else try self.writeTagName(),
                4 => {
                    try self.writeReceiver(depth - 1);
                    if (self.reader.boolean()) {
                        try self.write(" |> ");
                    } else {
                        self.indent += 1;
                        try self.maybeCommentSuffix();
                        try self.maybeCommentLine();
                        try self.writeNewline();
                        try self.write("|> ");
                        self.indent -= 1;
                    }
                    try self.writeFunctionName();
                    try self.writeCallArgs(depth);
                },
                5 => try self.writeExpr(depth - 1),
                else => unreachable,
            }
            try self.write(")");
            switch (suffix) {
                0 => {},
                1 => {
                    try self.write(".");
                    try self.writeFunctionName();
                    try self.writeCallArgs(depth);
                },
                2 => {
                    try self.write(".");
                    try self.writeSymbol(self.fieldRef());
                },
                3 => {
                    try self.write(".");
                    try self.writeTupleIndex();
                },
                4 => try self.writeCallArgs(depth),
                5 => try self.write("?"),
                else => unreachable,
            }
        },
        3 => {
            try self.writeQualifiedRef(callable, .function);
            try self.writeCallArgs(depth);
        },
        4 => try self.writeTagName(),
        else => unreachable,
    }
}

/// The receiver of a field access, method call, or other suffix, which
/// cannot be a literal.
fn writeReceiver(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    switch (self.choose(if (depth == 0) 2 else 6)) {
        0 => try self.writeBinding(try self.valueRef(not_effectful, .plain)),
        1 => try self.writeBinding(try self.mutableRef()),
        2 => {
            try self.writeFunctionName();
            try self.writeCallArgs(depth);
        },
        3 => {
            try self.write("(");
            try self.writeExpr(depth - 1);
            try self.write(")");
        },
        4 => try self.writeRecordExpr(depth, false),
        5 => try self.writeListExpr(depth),
        else => unreachable,
    }
}

fn writeCallArgs(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    try self.write("(");
    const count = self.choose(4);
    const multiline = self.choose(6) == 1;
    if (multiline) {
        self.indent += 1;
        try self.maybeCommentSuffix();
    }
    for (0..count) |index| {
        if (index != 0) try self.write(",");
        if (multiline) {
            if (index != 0) try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.writeNewline();
        } else if (index != 0) {
            try self.write(" ");
        }
        try self.writeExpr(depth - 1);
    }
    try self.writeTrailingComma(count);
    if (multiline) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        self.indent -= 1;
        try self.writeNewline();
    }
    try self.write(")");
}

fn writeListExpr(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    try self.write("[");
    const count = self.choose(4);
    const multiline = self.choose(6) == 1;
    if (multiline) {
        self.indent += 1;
        try self.maybeCommentSuffix();
    }
    for (0..count) |index| {
        if (index != 0) try self.write(",");
        if (multiline) {
            if (index != 0) try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.writeNewline();
        } else if (index != 0) {
            try self.write(" ");
        }
        try self.writeExpr(depth - 1);
    }
    try self.writeTrailingComma(count);
    if (multiline) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        self.indent -= 1;
        try self.writeNewline();
    }
    try self.write("]");
}

fn writeRecordExpr(self: *Self, depth: u8, update: bool) std.mem.Allocator.Error!void {
    try self.write("{");
    const multiline = self.choose(6) == 1;
    if (multiline) {
        self.indent += 1;
        try self.maybeCommentSuffix();
    }
    var count: usize = 0;
    if (update) {
        if (multiline) {
            try self.maybeCommentLine();
            try self.writeNewline();
            try self.write("..");
        } else {
            try self.write(" ..");
        }
        try self.writePostfixExpr(depth - 1);
        count += 1;
    }
    const field_count = if (update) self.reader.intRangeAtMost(u8, 1, 3) else self.choose(4);
    for (0..field_count) |_| {
        if (count != 0) try self.write(",");
        if (multiline) {
            if (count != 0) try self.maybeCommentSuffix();
            try self.maybeCommentLine();
            try self.writeNewline();
        } else {
            try self.write(" ");
        }
        if (self.choose(3) != 0) {
            try self.writeSymbol(try self.recordField());
            try self.write(": ");
            try self.writeExpr(depth - 1);
        } else {
            // `{ x }` is `{ x: x }`, so the field is named by a value.
            try self.writeBinding(try self.valueRef(StyleSet.initOne(.plain), .plain));
        }
        count += 1;
    }
    try self.writeTrailingComma(count);
    if (multiline) {
        try self.maybeCommentSuffix();
        try self.maybeCommentLine();
        self.indent -= 1;
        try self.writeNewline();
    } else if (count != 0) {
        try self.write(" ");
    }
    try self.write("}");
}

fn writeLeafExpr(self: *Self) std.mem.Allocator.Error!void {
    switch (self.choose(12)) {
        0 => try self.writeIntLiteral(),
        1 => try self.writeFracLiteral(),
        2 => try self.writeTypedInt(),
        3 => try self.writeSingleQuote(),
        4 => try self.writePlainString(),
        5 => try self.writeTagName(),
        6 => try self.write("[]"),
        7 => try self.write("{}"),
        8 => try self.writeFunctionName(),
        9 => try self.writeBinding(try self.mutableRef()),
        else => try self.writeBinding(try self.valueRef(any_style, .plain)),
    }
}

/// A callable value in scope, or a fresh function name, which a later
/// top-level declaration can define.
fn writeFunctionName(self: *Self) std.mem.Allocator.Error!void {
    if (self.pickValue(self.values.items, callable)) |binding| return self.writeBinding(binding);
    const binding: Binding = .{ .symbol = self.fresh(.function), .style = if (self.reader.boolean()) .effectful else .plain };
    try self.forward.append(self.allocator, binding);
    try self.writeBinding(binding);
}

/// `Owner.name`: usually a value an associated block declares, otherwise a
/// type and a fresh name of `kind`.
fn writeQualifiedRef(self: *Self, styles: StyleSet, kind: SymbolKind) std.mem.Allocator.Error!void {
    var count: usize = 0;
    for (self.associated.items) |item| {
        if (styles.contains(item.binding.style)) count += 1;
    }
    if (self.pickIndex(count)) |index| {
        var seen: usize = 0;
        for (self.associated.items) |item| {
            if (!styles.contains(item.binding.style)) continue;
            if (seen == index) {
                try self.writeSymbol(item.owner);
                try self.write(".");
                return self.writeBinding(item.binding);
            }
            seen += 1;
        }
        unreachable;
    }
    try self.writeSymbol(try self.typeRef());
    try self.write(".");
    try self.writeSymbol(self.fresh(kind));
}

fn writeInterpolatedString(self: *Self, depth: u8) std.mem.Allocator.Error!void {
    try self.write("\"");
    try self.writeStringChars();
    const count = self.reader.intRangeAtMost(u8, 1, 2);
    for (0..count) |_| {
        try self.write("${");
        try self.writePostfixExpr(depth - 1);
        try self.write("}");
        try self.writeStringChars();
    }
    try self.write("\"");
}

fn writeMultilineString(self: *Self) std.mem.Allocator.Error!void {
    const line_count = self.reader.intRangeAtMost(u8, 1, 2);
    for (0..line_count) |index| {
        if (index != 0) try self.writeNewline();
        try self.write("\\\\");
        try self.writeStringChars();
    }
    try self.writeNewline();
}

// Literals and names

fn writePlainString(self: *Self) std.mem.Allocator.Error!void {
    try self.write("\"");
    try self.writeStringChars();
    try self.write("\"");
}

/// String and comment contents never contain `#` or `\r`, so string literals
/// never confuse `fuzz-format`'s `collectComments` or `insertComments`.
fn writeStringChars(self: *Self) std.mem.Allocator.Error!void {
    const chars = "abcxyz ";
    const len = self.choose(5);
    for (0..len) |_| {
        try self.output.append(self.allocator, chars[self.choose(chars.len)]);
    }
}

fn writeIntLiteral(self: *Self) std.mem.Allocator.Error!void {
    try self.output.print(self.allocator, "{d}", .{self.reader.intRangeAtMost(u16, 0, 999)});
}

fn writeFracLiteral(self: *Self) std.mem.Allocator.Error!void {
    try self.output.print(self.allocator, "{d}.{d}", .{ self.choose(100), self.choose(100) });
}

fn writeTypedInt(self: *Self) std.mem.Allocator.Error!void {
    try self.writeIntLiteral();
    try self.write(".U8");
}

fn writeSingleQuote(self: *Self) std.mem.Allocator.Error!void {
    const chars = "abcxyz";
    try self.output.print(self.allocator, "'{c}'", .{chars[self.choose(chars.len)]});
}

fn writeTupleIndex(self: *Self) std.mem.Allocator.Error!void {
    try self.output.print(self.allocator, "{d}", .{self.choose(3)});
}

fn writeTrailingComma(self: *Self, count: usize) std.mem.Allocator.Error!void {
    if (count != 0 and self.choose(3) == 0) try self.write(",");
}

fn fresh(self: *Self, kind: SymbolKind) Symbol {
    const symbol: Symbol = .{ .kind = kind, .id = self.next_id };
    self.next_id += 1;
    return symbol;
}

// Name pools

fn openScope(self: *Self) Scope {
    const outer = self.scope;
    self.scope = .{
        .values = self.values.items.len,
        .pending_values = self.pending_values.items.len,
        .type_vars = self.type_vars.items.len,
    };
    self.scope_depth += 1;
    return outer;
}

fn closeScope(self: *Self, outer: Scope) void {
    self.values.shrinkRetainingCapacity(self.scope.values);
    self.pending_values.shrinkRetainingCapacity(self.scope.pending_values);
    self.type_vars.shrinkRetainingCapacity(self.scope.type_vars);
    self.scope = outer;
    self.scope_depth -= 1;
}

/// An index below `count` three times in four, or null for a fresh name.
/// Reads nothing when `count` is zero. Exhausted input reads zeros, which
/// pick the first name.
fn pickIndex(self: *Self, count: usize) ?usize {
    if (count == 0 or self.choose(4) == 3) return null;
    return self.reader.intRangeLessThan(usize, 0, count);
}

fn pickSymbol(self: *Self, symbols: []const Symbol) ?Symbol {
    const index = self.pickIndex(symbols.len) orelse return null;
    return symbols[index];
}

fn pickValue(self: *Self, bindings: []const Binding, styles: StyleSet) ?Binding {
    var count: usize = 0;
    for (bindings) |binding| {
        if (styles.contains(binding.style)) count += 1;
    }
    const index = self.pickIndex(count) orelse return null;
    var seen: usize = 0;
    for (bindings) |binding| {
        if (!styles.contains(binding.style)) continue;
        if (seen == index) return binding;
        seen += 1;
    }
    unreachable;
}

/// A value in scope written in one of `styles`, or a fresh value written in
/// `fallback`. A fresh plain value is a forward reference that a later
/// top-level declaration can define.
fn valueRef(self: *Self, styles: StyleSet, fallback: Style) std.mem.Allocator.Error!Binding {
    if (self.pickValue(self.values.items, styles)) |binding| return binding;
    const binding: Binding = .{ .symbol = self.fresh(.value), .style = fallback };
    if (fallback != .mutable) try self.forward.append(self.allocator, binding);
    return binding;
}

/// A `var` in scope. Without one, one time in four a fresh `$` name, which no
/// `var` declares, and otherwise a plain value.
fn mutableRef(self: *Self) std.mem.Allocator.Error!Binding {
    const mutable = StyleSet.initOne(.mutable);
    if (self.pickValue(self.values.items, mutable)) |binding| return binding;
    if (self.choose(4) == 3) return .{ .symbol = self.fresh(.value), .style = .mutable };
    return self.valueRef(StyleSet.initOne(.plain), .plain);
}

/// Bind a fresh name in the current scope.
fn bind(self: *Self, kind: SymbolKind, style: Style) std.mem.Allocator.Error!Binding {
    const binding: Binding = .{ .symbol = self.fresh(kind), .style = style };
    try self.values.append(self.allocator, binding);
    return binding;
}

/// The name a declaration defines: usually one waiting in this scope's
/// pending pool, which it leaves, otherwise a fresh one. It is in scope from
/// here on, its own definition included.
fn define(self: *Self, kind: SymbolKind, style: Style) std.mem.Allocator.Error!Binding {
    const waiting = self.pending_values.items.len - self.scope.pending_values;
    const forward = if (self.scope_depth == 0) self.forward.items.len else 0;
    if (self.pickIndex(waiting + forward)) |index| {
        const binding = if (index < waiting)
            self.pending_values.swapRemove(self.scope.pending_values + index)
        else
            self.forward.swapRemove(index - waiting);
        try self.values.append(self.allocator, binding);
        return binding;
    }
    return self.bind(kind, style);
}

/// A name exposed, provided or annotated: usually one waiting in this
/// scope's pending pool, otherwise a fresh one that starts waiting there.
fn expectValue(self: *Self, kind: SymbolKind, style: Style) std.mem.Allocator.Error!Binding {
    if (self.pickValue(self.pending_values.items[self.scope.pending_values..], any_style)) |binding| return binding;
    const binding: Binding = .{ .symbol = self.fresh(kind), .style = style };
    try self.pending_values.append(self.allocator, binding);
    return binding;
}

/// A name the header exposes, which a top-level declaration can define.
/// Always fresh, since exposing a name twice is redundant.
fn expose(self: *Self, kind: SymbolKind, style: Style) std.mem.Allocator.Error!Binding {
    const binding: Binding = .{ .symbol = self.fresh(kind), .style = style };
    try self.pending_values.append(self.allocator, binding);
    return binding;
}

/// A type the header exposes, which a top-level declaration can define.
fn exposeType(self: *Self) std.mem.Allocator.Error!Symbol {
    const symbol = self.fresh(.type);
    try self.pending_types.append(self.allocator, symbol);
    return symbol;
}

/// The type a top-level declaration defines: usually an exposed one, which
/// leaves the pending pool.
fn defineType(self: *Self) std.mem.Allocator.Error!Symbol {
    const symbol = if (self.pickIndex(self.pending_types.items.len)) |index|
        self.pending_types.swapRemove(index)
    else
        self.fresh(.type);
    try self.types.append(self.allocator, symbol);
    return symbol;
}

/// A type an import or a platform requirement brings into scope.
fn declareType(self: *Self) std.mem.Allocator.Error!Symbol {
    const symbol = self.fresh(.type);
    try self.types.append(self.allocator, symbol);
    return symbol;
}

/// A type the module has, or a fresh one that a later top-level type
/// declaration can define.
fn typeRef(self: *Self) std.mem.Allocator.Error!Symbol {
    if (self.pickSymbol(self.types.items)) |symbol| return symbol;
    const symbol = self.fresh(.type);
    try self.pending_types.append(self.allocator, symbol);
    return symbol;
}

/// A type variable of the current annotation, or a fresh one that joins it.
/// A type declaration's variables are its parameters, so there a fresh one
/// is undeclared, and is written only when the declaration has none.
fn typeVar(self: *Self) std.mem.Allocator.Error!Symbol {
    if (self.in_type_decl and self.type_vars.items.len != 0) {
        return self.type_vars.items[self.reader.intRangeLessThan(usize, 0, self.type_vars.items.len)];
    }
    if (self.pickSymbol(self.type_vars.items)) |symbol| return symbol;
    const symbol = self.fresh(.value);
    try self.type_vars.append(self.allocator, symbol);
    return symbol;
}

fn tagRef(self: *Self) Symbol {
    return self.pickSymbol(self.tags.items) orelse self.fresh(.tag);
}

fn fieldRef(self: *Self) Symbol {
    return self.pickSymbol(self.fields.items) orelse self.fresh(.field);
}

/// A field of a record expression: a known field, or a fresh one that the
/// module has from then on.
fn recordField(self: *Self) std.mem.Allocator.Error!Symbol {
    if (self.pickSymbol(self.fields.items)) |symbol| return symbol;
    const symbol = self.fresh(.field);
    try self.fields.append(self.allocator, symbol);
    return symbol;
}

fn writeBinding(self: *Self, binding: Binding) std.mem.Allocator.Error!void {
    switch (binding.style) {
        .plain => try self.writeSymbol(binding.symbol),
        .effectful => try self.writeEffectful(binding.symbol),
        .mutable => {
            try self.write("$");
            try self.writeSymbol(binding.symbol);
        },
    }
}

fn writeSymbol(self: *Self, symbol: Symbol) std.mem.Allocator.Error!void {
    try TypedCodeGenerator.writeSymbolTo(&self.output, self.allocator, symbol);
}

fn writeEffectful(self: *Self, symbol: Symbol) std.mem.Allocator.Error!void {
    try self.writeSymbol(symbol);
    try self.write("!");
}

fn writeNewline(self: *Self) std.mem.Allocator.Error!void {
    try self.write("\n");
    for (0..self.indent) |_| try self.write("    ");
}

fn write(self: *Self, text: []const u8) std.mem.Allocator.Error!void {
    try self.output.appendSlice(self.allocator, text);
}

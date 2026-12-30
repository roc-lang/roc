//! Type tables of `.boxy` workers.
//!
//! A worker whose scheme has hidden inputs (descriptors of its type
//! variables, dictionaries, literal thunks) takes one hidden argument: the
//! address of its type table, immutable static data that the lowering fills
//! for each instantiation the program reaches. A table's words are the
//! worker's inputs, in input order, followed by the words its body reads
//! that the inputs determine: descriptors of types written over its
//! variables, dictionaries, argument-record descriptors, and the tables of
//! the workers it calls.
//!
//! A lambda worker's table does not repeat the inputs of the worker that
//! creates it: its first input is its creator's table, and its other inputs
//! are only those its own scope adds (`InputLayout`). Its recipes name an
//! input of an enclosing scope as `inherited`, which filling the table
//! resolves through that chain of tables.
//!
//! A worker's needs list says what each word of its table is, as a recipe
//! over the worker's own inputs. Filling a table evaluates each recipe with
//! the instantiation's inputs, which are static, so every word is static
//! data too. A word is an address of static data, or a field's or variant's
//! position at the instantiation (design.md "Type Tables"): a generic body
//! reaches a component of an open row by position, never by name. Recipes
//! name types by `TypeId` and workers by `WorkerId`, both local to one
//! lowering; a needs list another unit reads is encoded with types and
//! workers named by their checked identities.

const std = @import("std");
const collections = @import("collections");
const lir_core = @import("lir_core");

const types = @import("types.zig");
const lower = @import("lower.zig");
const static_descs_file = @import("static_descs.zig");
const StaticDescs = static_descs_file.StaticDescs;

const Allocator = std.mem.Allocator;
const LIR = lir_core.LIR;
const TypeId = types.TypeId;
const NameId = types.NameId;
const WorkerId = lower.WorkerId;
const invariant = types.invariant;

/// The byte offset of word `index` of a table whose words are `ptr_bytes`
/// wide: the one accessor of the table format, shared with every consumer
/// of `LIR.DynOp.table_entry`.
pub const entryOffset = LIR.tableEntryOffset;

/// Names a recipe among one worker's recipes.
pub const RecipeId = enum(u32) { _ };

/// One word of a worker's table, over the worker's inputs.
pub const Recipe = union(enum) {
    /// Input word `index` of the worker's table.
    input: u32,
    /// Input `index` of the scope of the worker's creator, in the creator's
    /// scope order (`InputLayout`), which a lambda worker's table does not
    /// repeat: its value is read through the creator's table, its first
    /// input, when the table is filled.
    inherited: u32,
    /// The table `levels` steps up the worker's chain of creators: zero is
    /// the table holding this word, one its creator's (its first input),
    /// and so on (`InputLayout.scope_table`).
    scope_table: u32,
    /// The descriptor of `ty`, a type over the worker's variables that
    /// mentions one of them. `scoped` holds the override callables of the
    /// nominal types in its reach whose overrides only this worker's body
    /// can build (`ScopedOverride`).
    desc: struct {
        ty: TypeId,
        scoped: []const ScopedOverride = &.{},
        /// Stored descriptors already belong to their producer's scope.
        substitute_inputs: bool = true,
    },
    /// The descriptor of an erased call's packed argument record: `leading`
    /// pointer-sized words, then values of the types whose descriptors
    /// `elems` are, in declared order. Capture-record purpose is explicit:
    /// only those descriptors carry producer metadata in function-storing CTFE.
    args_desc: struct { leading: u32, elems: []const Operand, capture_record: bool = false },
    /// An immortal erased callable of worker `entry` capturing `captures`.
    callable: struct { entry: WorkerId, captures: []const Operand },
    /// The table of `worker` at the inputs `inputs`.
    table: struct { worker: WorkerId, inputs: []const Operand },
    /// The discriminant of the tag `name` under the tag union the
    /// descriptor `desc` describes: an integer word.
    tag_index: struct { desc: Operand, name: NameId },
    /// The label-order index of the field `name` of the record the descriptor
    /// `desc` describes: an integer word.
    field_index: struct { desc: Operand, name: NameId },
    /// The update plan of a record update from a base the descriptor
    /// `base` describes to a result `result` describes, the update setting
    /// the fields `names` in that order (`StaticDescs.updatePlan`).
    update_plan: struct { base: Operand, result: Operand, names: []const NameId },
    /// The coercion plan from values the descriptor `from` describes to
    /// values `to` describes (`StaticDescs.adaptPlan`).
    adapt_plan: struct { from: Operand, to: Operand },
    /// The names block of the type the descriptor `desc` describes
    /// (`StaticDescs.namesWord`): a node, or the null word for a type with
    /// no label in its reach.
    names_block: struct { desc: Operand },
    /// The descriptor of the rest of an open row's record whose descriptor
    /// is `desc`, the row naming the fields `names`: the record's own
    /// descriptor with those fields as padding (`StaticDescs.restDescriptor`).
    rest_desc: struct { desc: Operand, names: []const NameId },
};

/// What a recipe reads: another recipe of the same worker, or a static word.
pub const Operand = union(enum) {
    recipe: RecipeId,
    static: StaticDescs.CaptureWord,
};

/// The override callables a descriptor holds for the nominal type `nominal`
/// (a type over the worker's variables), in `Methods` order, where no
/// static descriptor can hold them: a method declared in a function body,
/// one whose requirements the worker's own dictionaries discharge, or one
/// whose evidence only checking's record gives (design.md "Derived Comparison
/// Evidence"). A null method is the one the type itself selects, if any.
pub const ScopedOverride = struct { nominal: TypeId, methods: [3]?Operand };

/// How many descriptors, dictionaries and literal arguments a scope holds.
pub const InputCounts = struct {
    descs: u32 = 0,
    dicts: u32 = 0,
    literals: u32 = 0,

    pub fn total(self: InputCounts) u32 {
        return self.descs + self.dicts + self.literals;
    }
};

/// Where a worker's scope inputs are. A worker's scope is, in order, the
/// descriptors of its variables, its dictionaries, then its literal
/// arguments. A lambda worker's scope extends its creator's: its variables
/// follow the creator's, and its own dictionaries and literal arguments lead
/// the creator's (`lower.Worker.dict_scopes`). Its table's inputs are its
/// creator's table, when the creator has one (`scope_table`), then only the
/// inputs its own scope adds; every other worker's inputs are its scope.
pub const InputLayout = struct {
    /// Whether the first input is the creator's table.
    scope_table: bool = false,
    /// The creator's scope, which the table reads through its first input.
    inherited: InputCounts = .{},
    /// The inputs the worker's own scope adds.
    own: InputCounts = .{},

    /// A worker that inherits no scope, whose inputs are its scope.
    pub fn flat(own: InputCounts) InputLayout {
        return .{ .own = own };
    }

    /// The number of the worker's table inputs.
    pub fn inputCount(self: InputLayout) u32 {
        return @as(u32, @intFromBool(self.scope_table)) + self.own.total();
    }

    /// The number of the worker's scope inputs.
    pub fn scopeCounts(self: InputLayout) InputCounts {
        return .{
            .descs = self.inherited.descs + self.own.descs,
            .dicts = self.inherited.dicts + self.own.dicts,
            .literals = self.inherited.literals + self.own.literals,
        };
    }

    /// Whether the worker's scope is its creator's: it inherits a scope and
    /// adds nothing to it.
    pub fn passesThrough(self: InputLayout) bool {
        return self.scope_table and self.own.total() == 0;
    }

    pub const Location = union(enum) {
        /// The worker's own table input.
        input: u32,
        /// The creator's scope input.
        inherited: u32,
    };

    /// Where scope input `index` is.
    pub fn locate(self: InputLayout, index: u32) Location {
        const base: u32 = @intFromBool(self.scope_table);
        const scope = self.scopeCounts();
        if (index < scope.descs) {
            if (index < self.inherited.descs) return .{ .inherited = index };
            return .{ .input = base + index - self.inherited.descs };
        }
        const dict = index - scope.descs;
        if (dict < scope.dicts) {
            if (dict < self.own.dicts) return .{ .input = base + self.own.descs + dict };
            return .{ .inherited = self.inherited.descs + dict - self.own.dicts };
        }
        const literal = dict - scope.dicts;
        if (literal >= scope.literals) invariant("a scope input index is past its worker's scope");
        if (literal < self.own.literals) return .{ .input = base + self.own.descs + self.own.dicts + literal };
        return .{ .inherited = self.inherited.descs + self.inherited.dicts + literal - self.own.literals };
    }
};

/// The descriptor-guided operations a worker's body performs on the
/// descriptor table word `word` holds.
pub const Demand = struct { word: u32, ops: StaticDescs.OpSet };

/// A worker's needs list: what each word of its table is.
pub const Needs = struct {
    /// How many inputs lead the table.
    input_count: u32,
    /// The worker's recipes, which `slots` and one another name.
    recipes: []const Recipe,
    /// The recipe of table word `input_count + index`.
    slots: []const RecipeId,
    /// The descriptor-guided operations the worker's body performs on the
    /// descriptor table words name, by ascending word (design.md "Type
    /// Descriptors"): filling a table demands each operation of the
    /// descriptor its word holds there.
    demand: []const Demand = &.{},

    /// The recipe of table word `word`; null for an input.
    pub fn slotRecipe(self: Needs, word: u32) ?RecipeId {
        if (word < self.input_count) return null;
        const index = word - self.input_count;
        if (index >= self.slots.len) invariant("a table read names a word past its worker's needs");
        return self.slots[index];
    }

    /// The number of words of the worker's tables.
    pub fn wordCount(self: Needs) u32 {
        return self.input_count + @as(u32, @intCast(self.slots.len));
    }
};

/// The recipes one worker's lowering builds, one recipe per content: a
/// recipe built twice is one recipe. A recipe that may lead back to itself
/// (a dictionary whose requirements capture it, or the descriptor of a
/// nominal type whose override captures that descriptor) is reserved first,
/// named by the recipes it reaches, and given its content afterwards; a
/// reserved recipe given a content another recipe already has is that
/// recipe (`resolve`).
pub const Recipes = struct {
    arena: std.heap.ArenaAllocator,
    items: std.ArrayList(Entry) = .empty,
    interned: std.HashMapUnmanaged(Recipe, RecipeId, Context, std.hash_map.default_max_load_percentage) = .empty,

    const Entry = union(enum) {
        reserved,
        content: Recipe,
        /// The recipe is the recipe it names.
        same: RecipeId,
    };

    pub fn init(allocator: Allocator) Recipes {
        return .{ .arena = std.heap.ArenaAllocator.init(allocator) };
    }

    pub fn deinit(self: *Recipes) void {
        const allocator = self.arena.child_allocator;
        self.items.deinit(allocator);
        self.interned.deinit(allocator);
        self.arena.deinit();
    }

    /// The recipe `recipe`, interned by its content. Its slices are copied.
    pub fn intern(self: *Recipes, recipe: Recipe) Allocator.Error!RecipeId {
        const allocator = self.arena.child_allocator;
        if (self.interned.get(recipe)) |existing| return existing;
        const owned = try self.own(recipe);
        const id: RecipeId = @fromBackingInt(@intCast(self.items.items.len));
        try self.items.append(allocator, .{ .content = owned });
        try self.interned.put(allocator, owned, id);
        return id;
    }

    /// A recipe whose content `set` (or `setSame`) gives once the recipes
    /// it reaches exist.
    pub fn reserve(self: *Recipes) Allocator.Error!RecipeId {
        const id: RecipeId = @fromBackingInt(@intCast(self.items.items.len));
        try self.items.append(self.arena.child_allocator, .reserved);
        return id;
    }

    /// Give reserved recipe `id` its content: a callable, a table, or a
    /// descriptor, the kinds that can lead back to themselves. Where a
    /// recipe already has that content, `id` is that recipe.
    pub fn set(self: *Recipes, id: RecipeId, recipe: Recipe) Allocator.Error!void {
        std.debug.assert(self.items.items[@backingInt(id)] == .reserved);
        switch (recipe) {
            .callable, .table, .desc => {},
            .input, .inherited, .scope_table, .args_desc, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => invariant("a reserved recipe is not a callable, a table, or a descriptor"),
        }
        if (self.interned.get(recipe)) |existing| {
            self.items.items[@backingInt(id)] = .{ .same = existing };
            return;
        }
        const owned = try self.own(recipe);
        self.items.items[@backingInt(id)] = .{ .content = owned };
        try self.interned.put(self.arena.child_allocator, owned, id);
    }

    /// Make reserved recipe `id` the recipe `target`.
    pub fn setSame(self: *Recipes, id: RecipeId, target: RecipeId) void {
        std.debug.assert(self.items.items[@backingInt(id)] == .reserved);
        const resolved = self.resolve(target);
        if (resolved == id) invariant("a reserved recipe was made itself");
        self.items.items[@backingInt(id)] = .{ .same = resolved };
    }

    /// The recipe `id` is: itself, or the recipe whose content it was given.
    pub fn resolve(self: *const Recipes, id: RecipeId) RecipeId {
        var current = id;
        while (true) switch (self.items.items[@backingInt(current)]) {
            .same => |next| current = next,
            .reserved, .content => return current,
        };
    }

    /// Recipe `id`'s content, or null while it is reserved and not yet set.
    pub fn peek(self: *const Recipes, id: RecipeId) ?Recipe {
        return switch (self.items.items[@backingInt(self.resolve(id))]) {
            .content => |recipe| recipe,
            .reserved => null,
            .same => unreachable, // resolve follows every alias and returns only reserved or content entries
        };
    }

    pub fn get(self: *const Recipes, id: RecipeId) Recipe {
        return self.peek(id) orelse invariant("a reserved recipe was read before it was set");
    }

    /// The needs list of a worker with `input_count` inputs, whose table's remaining words
    /// are `slots`, allocated in `allocator`: the recipes the slots reach,
    /// numbered in the order a walk from the slots first reaches them, so
    /// equal lists are equal data. `demand` names table words, sorted by
    /// word.
    pub fn needs(self: *const Recipes, allocator: Allocator, scratch: Allocator, input_count: u32, slots: []const RecipeId, demand: []const Demand) Allocator.Error!Needs {
        var numbers = try collections.OptionalIndexColumn(RecipeId).initFilled(scratch, self.items.items.len);
        defer numbers.deinit(scratch);
        var order: std.ArrayList(RecipeId) = .empty;
        defer order.deinit(scratch);
        var pending: std.ArrayList(RecipeId) = .empty;
        defer pending.deinit(scratch);
        var operands: std.ArrayList(Operand) = .empty;
        defer operands.deinit(scratch);
        // Each slot's walk, depth first and in operand order.
        for (slots) |slot| {
            try pending.append(scratch, self.resolve(slot));
            while (pending.pop()) |id| {
                if (numbers.isPresent(@backingInt(id))) continue;
                numbers.set(@backingInt(id), @fromBackingInt(@as(u32, @intCast(order.items.len))));
                try order.append(scratch, id);
                operands.clearRetainingCapacity();
                try appendOperands(scratch, &operands, self.get(id));
                var index = operands.items.len;
                while (index > 0) {
                    index -= 1;
                    switch (operands.items[index]) {
                        .recipe => |next| {
                            const resolved = self.resolve(next);
                            if (!numbers.isPresent(@backingInt(resolved))) try pending.append(scratch, resolved);
                        },
                        .static => {},
                    }
                }
            }
        }
        const Numbering = collections.OptionalIndexColumn(RecipeId).View;
        const numbered_view = numbers.view();
        const renumber = struct {
            fn operand(recipes: *const Recipes, numbered: Numbering, value: Operand) Operand {
                return switch (value) {
                    .recipe => |id| .{ .recipe = numbered.get(@backingInt(recipes.resolve(id))).? },
                    .static => value,
                };
            }
            fn all(alloc: Allocator, recipes: *const Recipes, numbered: Numbering, values: []const Operand) Allocator.Error![]const Operand {
                const out = try alloc.alloc(Operand, values.len);
                for (out, values) |*slot, value| slot.* = operand(recipes, numbered, value);
                return out;
            }
        };
        const recipes = try allocator.alloc(Recipe, order.items.len);
        for (recipes, order.items) |*recipe, id| recipe.* = switch (self.get(id)) {
            .input, .inherited, .scope_table => self.get(id),
            .desc => |desc| blk: {
                const scoped = try allocator.alloc(ScopedOverride, desc.scoped.len);
                for (scoped, desc.scoped) |*out, override| {
                    out.* = .{ .nominal = override.nominal, .methods = undefined };
                    for (&out.methods, override.methods) |*method, maybe| method.* = if (maybe) |value| renumber.operand(self, numbered_view, value) else null;
                }
                break :blk .{ .desc = .{ .ty = desc.ty, .scoped = scoped, .substitute_inputs = desc.substitute_inputs } };
            },
            .args_desc => |args| .{ .args_desc = .{ .leading = args.leading, .elems = try renumber.all(allocator, self, numbered_view, args.elems), .capture_record = args.capture_record } },
            .callable => |callable| .{ .callable = .{ .entry = callable.entry, .captures = try renumber.all(allocator, self, numbered_view, callable.captures) } },
            .table => |table| .{ .table = .{ .worker = table.worker, .inputs = try renumber.all(allocator, self, numbered_view, table.inputs) } },
            .tag_index => |tag| .{ .tag_index = .{ .desc = renumber.operand(self, numbered_view, tag.desc), .name = tag.name } },
            .field_index => |field| .{ .field_index = .{ .desc = renumber.operand(self, numbered_view, field.desc), .name = field.name } },
            .update_plan => |update| .{ .update_plan = .{ .base = renumber.operand(self, numbered_view, update.base), .result = renumber.operand(self, numbered_view, update.result), .names = try allocator.dupe(NameId, update.names) } },
            .adapt_plan => |plan| .{ .adapt_plan = .{ .from = renumber.operand(self, numbered_view, plan.from), .to = renumber.operand(self, numbered_view, plan.to) } },
            .names_block => |block| .{ .names_block = .{ .desc = renumber.operand(self, numbered_view, block.desc) } },
            .rest_desc => |rest| .{ .rest_desc = .{ .desc = renumber.operand(self, numbered_view, rest.desc), .names = try allocator.dupe(NameId, rest.names) } },
        };
        const numbered_slots = try allocator.alloc(RecipeId, slots.len);
        for (numbered_slots, slots) |*out, slot| out.* = numbers.get(@backingInt(self.resolve(slot))).?;
        for (demand, 0..) |entry, index| {
            if (entry.word >= input_count + slots.len) invariant("a descriptor demand names a word past its worker's table");
            if (index != 0 and demand[index - 1].word >= entry.word) invariant("a needs list's demand is not sorted by word");
        }
        return .{ .input_count = input_count, .recipes = recipes, .slots = numbered_slots, .demand = try allocator.dupe(Demand, demand) };
    }

    /// `recipe` with its slices copied into the arena.
    fn own(self: *Recipes, recipe: Recipe) Allocator.Error!Recipe {
        const arena = self.arena.allocator();
        return switch (recipe) {
            .input, .inherited, .scope_table => recipe,
            .desc => |desc| .{ .desc = .{ .ty = desc.ty, .scoped = try arena.dupe(ScopedOverride, desc.scoped), .substitute_inputs = desc.substitute_inputs } },
            .args_desc => |args| .{ .args_desc = .{ .leading = args.leading, .elems = try arena.dupe(Operand, args.elems), .capture_record = args.capture_record } },
            .callable => |callable| .{ .callable = .{ .entry = callable.entry, .captures = try arena.dupe(Operand, callable.captures) } },
            .table => |table| .{ .table = .{ .worker = table.worker, .inputs = try arena.dupe(Operand, table.inputs) } },
            .tag_index, .field_index, .adapt_plan, .names_block => recipe,
            .update_plan => |update| .{ .update_plan = .{ .base = update.base, .result = update.result, .names = try arena.dupe(NameId, update.names) } },
            .rest_desc => |rest| .{ .rest_desc = .{ .desc = rest.desc, .names = try arena.dupe(NameId, rest.names) } },
        };
    }

    const Context = struct {
        pub fn hash(_: Context, recipe: Recipe) u64 {
            var hasher = std.hash.Wyhash.init(0);
            hashRecipe(&hasher, recipe);
            return hasher.final();
        }

        pub fn eql(_: Context, a: Recipe, b: Recipe) bool {
            return recipesEqual(a, b);
        }
    };
};

/// Append the operands `recipe` reads, in order.
pub fn appendOperands(allocator: Allocator, out: *std.ArrayList(Operand), recipe: Recipe) Allocator.Error!void {
    switch (recipe) {
        .input, .inherited, .scope_table => {},
        .desc => |desc| for (desc.scoped) |override| {
            for (override.methods) |method| if (method) |operand| try out.append(allocator, operand);
        },
        .args_desc => |args| try out.appendSlice(allocator, args.elems),
        .callable => |callable| try out.appendSlice(allocator, callable.captures),
        .table => |table| try out.appendSlice(allocator, table.inputs),
        .tag_index => |tag| try out.append(allocator, tag.desc),
        .field_index => |field| try out.append(allocator, field.desc),
        .update_plan => |update| try out.appendSlice(allocator, &.{ update.base, update.result }),
        .adapt_plan => |plan| try out.appendSlice(allocator, &.{ plan.from, plan.to }),
        .names_block => |block| try out.append(allocator, block.desc),
        .rest_desc => |rest| try out.append(allocator, rest.desc),
    }
}

/// Where an evaluation reads a worker's recipes: the recipes its lowering
/// is building, or its needs list.
pub const Source = union(enum) {
    building: *const Recipes,
    needs: *const Needs,

    fn get(self: Source, id: RecipeId) Recipe {
        return switch (self) {
            .building => |recipes| recipes.get(id),
            .needs => |needs| needs.recipes[@backingInt(id)],
        };
    }

    fn resolve(self: Source, id: RecipeId) RecipeId {
        return switch (self) {
            .building => |recipes| recipes.resolve(id),
            .needs => id,
        };
    }

    fn count(self: Source) usize {
        return switch (self) {
            .building => |recipes| recipes.items.items.len,
            .needs => |needs| needs.recipes.len,
        };
    }
};

/// The words a worker's recipes are at one instantiation, whose inputs are
/// static words: each recipe evaluated once, a group of recipes that lead
/// back to one another (`Recipes`) evaluated together. A cyclic group is
/// interned by its content program-wide, so equal groups are the same
/// static data wherever they are evaluated, and the tables keyed by their
/// words are too.
pub const Evaluation = struct {
    program: *lower.Program,
    allocator: Allocator,
    source: Source,
    inputs: []const StaticDescs.CaptureWord,
    /// Where the worker's scope inputs are among `inputs`.
    layout: InputLayout,
    /// The table being filled, which `scope_table` zero names; null for an
    /// evaluation of recipes that read no input.
    self_table: ?StaticDescs.CaptureWord,
    words: std.ArrayList(?StaticDescs.CaptureWord) = .empty,
    /// The search's order of visit and low link of each recipe it visited,
    /// and whether it is on the search's stack.
    visit: std.ArrayList(u32) = .empty,
    low: std.ArrayList(u32) = .empty,
    on_stack: std.ArrayList(bool) = .empty,
    stack: std.ArrayList(RecipeId) = .empty,
    /// The next visit order. Orders are issued from one, so zero marks an
    /// unvisited recipe.
    visited: u32 = 1,
    /// The search's frames and, after one another, each frame's operands;
    /// both empty between searches.
    frames: std.ArrayList(Frame) = .empty,
    frame_operands: std.ArrayList(Operand) = .empty,
    /// The members of the group being evaluated, and the operands
    /// `readsItself` lists; scratch kept with its capacity.
    group: std.ArrayList(RecipeId) = .empty,
    own_operands: std.ArrayList(Operand) = .empty,

    const unvisited: u32 = 0;

    pub fn init(program: *lower.Program, source: Source, inputs: []const StaticDescs.CaptureWord, layout: InputLayout, self_table: ?StaticDescs.CaptureWord) Evaluation {
        if (inputs.len != layout.inputCount()) invariant("a table's inputs differ from its worker's input layout");
        return .{ .program = program, .allocator = program.allocator, .source = source, .inputs = inputs, .layout = layout, .self_table = self_table };
    }

    /// The creator's table, this table's first input.
    fn creatorTable(self: *const Evaluation) u32 {
        if (!self.layout.scope_table) invariant("a table recipe reads a creator's scope its worker does not inherit");
        return switch (self.inputs[0]) {
            .table => |node| node,
            .desc, .scoped_desc, .callable, .node, .zero, .int => invariant("a lambda table's first input is not its creator's table"),
        };
    }

    /// The word of scope input `index` (`InputLayout.locate`).
    fn scopeWord(self: *Evaluation, index: u32) Allocator.Error!StaticDescs.CaptureWord {
        return switch (self.layout.locate(index)) {
            .input => |input| self.inputs[input],
            .inherited => |inherited| try self.program.inheritedWord(self.creatorTable(), inherited),
        };
    }

    pub fn deinit(self: *Evaluation) void {
        self.words.deinit(self.allocator);
        self.visit.deinit(self.allocator);
        self.low.deinit(self.allocator);
        self.on_stack.deinit(self.allocator);
        self.stack.deinit(self.allocator);
        self.frames.deinit(self.allocator);
        self.frame_operands.deinit(self.allocator);
        self.group.deinit(self.allocator);
        self.own_operands.deinit(self.allocator);
    }

    /// The word of recipe `named` at this instantiation.
    pub fn word(self: *Evaluation, named: RecipeId) Allocator.Error!StaticDescs.CaptureWord {
        const id = self.source.resolve(named);
        try self.grow();
        if (self.words.items[@backingInt(id)]) |known| return known;
        try self.search(id);
        return self.words.items[@backingInt(id)] orelse invariant("a table recipe was searched but not evaluated");
    }

    /// The word of `operand`, whose recipe has been evaluated.
    fn operandWord(self: *const Evaluation, operand: Operand) StaticDescs.CaptureWord {
        return switch (operand) {
            .static => |static| static,
            .recipe => |id| self.words.items[@backingInt(self.source.resolve(id))] orelse invariant("a table recipe reads a recipe evaluated after it"),
        };
    }

    fn grow(self: *Evaluation) Allocator.Error!void {
        const count = self.source.count();
        const old = self.words.items.len;
        if (count == old) return;
        try self.words.resize(self.allocator, count);
        try self.visit.resize(self.allocator, count);
        try self.low.resize(self.allocator, count);
        try self.on_stack.resize(self.allocator, count);
        @memset(self.words.items[old..], null);
        @memset(self.visit.items[old..], unvisited);
        @memset(self.on_stack.items[old..], false);
    }

    /// A visited recipe and its operands, `frame_operands[start..end]`.
    const Frame = struct { id: RecipeId, start: usize, end: usize, next: usize };

    /// Evaluate every recipe `root` reaches that has no word yet, a strongly
    /// connected group at a time, each after the groups it reads (Tarjan's
    /// search, with an explicit stack).
    fn search(self: *Evaluation, root: RecipeId) Allocator.Error!void {
        // A group's evaluation never searches again, so the search's frames
        // are this evaluation's own.
        const frames = &self.frames;
        std.debug.assert(frames.items.len == 0 and self.frame_operands.items.len == 0);
        defer {
            frames.clearRetainingCapacity();
            self.frame_operands.clearRetainingCapacity();
        }
        try self.enter(root);
        while (frames.items.len != 0) {
            const top = &frames.items[frames.items.len - 1];
            if (top.start + top.next < top.end) {
                const operand = self.frame_operands.items[top.start + top.next];
                top.next += 1;
                const next = switch (operand) {
                    .recipe => |id| self.source.resolve(id),
                    .static => continue,
                };
                if (self.words.items[@backingInt(next)] != null) continue;
                if (self.visit.items[@backingInt(next)] == unvisited) {
                    try self.enter(next);
                } else if (self.on_stack.items[@backingInt(next)]) {
                    const from = @backingInt(top.id);
                    self.low.items[from] = @min(self.low.items[from], self.visit.items[@backingInt(next)]);
                }
                continue;
            }
            const done = frames.pop().?;
            self.frame_operands.shrinkRetainingCapacity(done.start);
            const id = @backingInt(done.id);
            if (frames.items.len != 0) {
                const parent = @backingInt(frames.items[frames.items.len - 1].id);
                self.low.items[parent] = @min(self.low.items[parent], self.low.items[id]);
            }
            if (self.low.items[id] != self.visit.items[id]) continue;
            // `done` heads a group: the stack's recipes from it on.
            const start = std.mem.findScalarLast(RecipeId, self.stack.items, done.id) orelse invariant("a searched recipe left the search's stack");
            self.group.clearRetainingCapacity();
            try self.group.appendSlice(self.allocator, self.stack.items[start..]);
            const members = self.group.items;
            self.stack.shrinkRetainingCapacity(start);
            for (members) |member| self.on_stack.items[@backingInt(member)] = false;
            try self.evaluateGroup(members);
        }
    }

    fn enter(self: *Evaluation, id: RecipeId) Allocator.Error!void {
        const start = self.frame_operands.items.len;
        try appendOperands(self.allocator, &self.frame_operands, self.source.get(id));
        self.visit.items[@backingInt(id)] = self.visited;
        self.low.items[@backingInt(id)] = self.visited;
        self.visited += 1;
        self.on_stack.items[@backingInt(id)] = true;
        try self.stack.append(self.allocator, id);
        try self.frames.append(self.allocator, .{ .id = id, .start = start, .end = self.frame_operands.items.len, .next = 0 });
    }

    /// Evaluate the strongly connected group `members`.
    fn evaluateGroup(self: *Evaluation, members: []const RecipeId) Allocator.Error!void {
        if (members.len == 1 and !try self.readsItself(members[0])) {
            self.words.items[@backingInt(members[0])] = try self.evaluateOne(self.source.get(members[0]));
            return;
        }
        try self.evaluateCycle(members);
    }

    fn readsItself(self: *Evaluation, id: RecipeId) Allocator.Error!bool {
        const operands = &self.own_operands;
        operands.clearRetainingCapacity();
        try appendOperands(self.allocator, operands, self.source.get(id));
        for (operands.items) |operand| switch (operand) {
            .recipe => |next| if (self.source.resolve(next) == id) return true,
            .static => {},
        };
        return false;
    }

    /// The word of `recipe`, every recipe it reads evaluated.
    fn evaluateOne(self: *Evaluation, recipe: Recipe) Allocator.Error!StaticDescs.CaptureWord {
        const program = self.program;
        return switch (recipe) {
            .input => |index| if (index < self.inputs.len) self.inputs[index] else invariant("a table recipe reads an input its instantiation lacks"),
            .inherited => |index| try self.program.inheritedWord(self.creatorTable(), index),
            .scope_table => |levels| if (levels == 0)
                self.self_table orelse invariant("a recipe naming its own table was evaluated outside a table")
            else
                try self.program.ancestorTable(self.creatorTable(), levels - 1),
            .desc => |desc| try self.descWord(desc.ty, desc.scoped, desc.substitute_inputs),
            .args_desc => |args| blk: {
                const elems = try self.allocator.alloc(TypeId, args.elems.len);
                defer self.allocator.free(elems);
                var entries: std.ArrayList(StaticDescs.ScopedMethods) = .empty;
                defer entries.deinit(self.allocator);
                for (elems, args.elems) |*elem, operand| {
                    const elem_word = self.operandWord(operand);
                    elem.* = describedType(elem_word);
                    try self.appendScope(&entries, elem_word);
                }
                const scope = try program.static_descs.internScope(entries.items);
                break :blk .{ .node = (try program.static_descs.argsDescriptor(args.leading, elems, scope, args.capture_record)).node };
            },
            .callable => |callable| blk: {
                const words = try self.operandWords(callable.captures);
                defer self.allocator.free(words);
                break :blk .{ .callable = (try program.static_descs.dictionary(program.worker(callable.entry).proc, words)).node };
            },
            .table => |table| blk: {
                const words = try self.operandWords(table.inputs);
                defer self.allocator.free(words);
                break :blk .{ .table = (try program.static_descs.table(table.worker, words)).node };
            },
            .tag_index => |tag| .{ .int = try program.static_descs.variantPosition(describedType(self.operandWord(tag.desc)), tag.name) },
            .field_index => |field| .{ .int = try program.static_descs.fieldPosition(describedType(self.operandWord(field.desc)), field.name) },
            .update_plan => |update| .{ .node = try program.static_descs.updatePlan(describedType(self.operandWord(update.base)), describedType(self.operandWord(update.result)), update.names) },
            .adapt_plan => |plan| .{ .node = try program.static_descs.adaptPlan(self.operandWord(plan.from), self.operandWord(plan.to)) },
            .names_block => |block| try program.static_descs.namesWord(self.operandWord(block.desc)),
            .rest_desc => |rest| .{ .node = try program.static_descs.restDescriptor(self.operandWord(rest.desc), rest.names) },
        };
    }

    fn operandWords(self: *Evaluation, operands: []const Operand) Allocator.Error![]StaticDescs.CaptureWord {
        const words = try self.allocator.alloc(StaticDescs.CaptureWord, operands.len);
        for (words, operands) |*out, operand| out.* = self.operandWord(operand);
        return words;
    }

    /// The type a descriptor word describes.
    fn describedType(word_: StaticDescs.CaptureWord) TypeId {
        return switch (word_) {
            .desc => |ty| ty,
            .scoped_desc => |scoped| scoped.ty,
            .callable, .table, .node, .zero, .int => invariant("a type table's descriptor word is not a descriptor"),
        };
    }

    /// Append the override scope of descriptor word `word_`'s entries,
    /// merging those `entries` has.
    fn appendScope(self: *Evaluation, entries: *std.ArrayList(StaticDescs.ScopedMethods), word_: StaticDescs.CaptureWord) Allocator.Error!void {
        const scope = switch (word_) {
            .scoped_desc => |scoped| scoped.scope,
            .desc => return,
            .callable, .table, .node, .zero, .int => invariant("a type table's descriptor word is not a descriptor"),
        };
        for (self.program.static_descs.scopeEntries(scope)) |entry| try mergeEntry(self.allocator, self.program, entries, entry);
    }

    /// The variables of the worker's scope that `ty` and the nominal types
    /// of `scoped` mention, ascending, with their descriptor words and the
    /// types those describe.
    const Instance = struct {
        variables: std.ArrayList(u32) = .empty,
        words: std.ArrayList(StaticDescs.CaptureWord) = .empty,
        bindings: lower.Bindings.Map = .empty,

        fn deinit(self: *Instance, allocator: Allocator) void {
            self.variables.deinit(allocator);
            self.words.deinit(allocator);
            self.bindings.deinit(allocator);
        }
    };

    /// With `representation`, only the variables `ty`'s representation
    /// depends on (`lower.Program.appendTypeVariables`).
    fn instance(self: *Evaluation, ty: TypeId, scoped: []const ScopedOverride, representation: bool) Allocator.Error!Instance {
        var result: Instance = .{};
        errdefer result.deinit(self.allocator);
        var found: lower.Program.TypeVariables = .{};
        defer found.deinit(self.allocator);
        const mentions: lower.Program.Mentions = if (representation) .representation else .variables;
        try self.program.appendTypeVariables(self.allocator, ty, mentions, &found);
        for (scoped) |override| try self.program.appendTypeVariables(self.allocator, override.nominal, mentions, &found);
        std.mem.swap(std.ArrayList(u32), &result.variables, &found.list);
        std.mem.sortUnstable(u32, result.variables.items, {}, std.sort.asc(u32));
        try result.words.ensureTotalCapacity(self.allocator, result.variables.items.len);
        for (result.variables.items) |variable| {
            const word_ = try self.scopeWord(variable);
            result.words.appendAssumeCapacity(word_);
            try result.bindings.put(self.allocator, variable, describedType(word_));
        }
        return result;
    }

    /// The descriptor word of the type `ty` over the worker's variables at
    /// this instantiation: the type with each variable it mentions at the
    /// type that variable's descriptor describes, in the override scope of
    /// those descriptors and of `scoped`.
    fn descWord(self: *Evaluation, ty: TypeId, scoped: []const ScopedOverride, substitute_inputs: bool) Allocator.Error!StaticDescs.CaptureWord {
        const program = self.program;
        var inst: Instance = if (substitute_inputs) try self.instance(ty, scoped, true) else .{};
        defer inst.deinit(self.allocator);
        const bindings: lower.Bindings = .{ .sparse = &inst.bindings };
        var entries: std.ArrayList(StaticDescs.ScopedMethods) = .empty;
        defer entries.deinit(self.allocator);
        for (inst.words.items) |input| try self.appendScope(&entries, input);
        const closed = if (substitute_inputs) try program.substituteRepresentationIn(self.allocator, ty, bindings) else ty;
        if (!try program.converter().representationClosed(closed)) invariant("a table's descriptor recipe is open at its instantiation");
        for (scoped) |override| {
            var methods: [3]?StaticDescs.CaptureWord = .{ null, null, null };
            for (&methods, override.methods) |*method, maybe| method.* = if (maybe) |operand| self.operandWord(operand) else null;
            try mergeEntry(self.allocator, program, &entries, .{ .nominal = if (substitute_inputs) try program.substituteRepresentationIn(self.allocator, override.nominal, bindings) else override.nominal, .methods = methods });
        }
        const scope = try program.static_descs.restrictScope(try program.static_descs.internScope(entries.items), closed);
        if (scope == .none) return .{ .desc = closed };
        return .{ .scoped_desc = .{ .ty = closed, .scope = scope } };
    }

    /// Evaluate the cyclic group `members`, from the group interned under
    /// its content if one was, otherwise reserving its callables, then
    /// evaluating its descriptors and tables, which read those callables,
    /// then filling the callables. The group's content is its smallest key
    /// over each member as head, so it is the same whichever member the
    /// search entered the group by.
    fn evaluateCycle(self: *Evaluation, members: []const RecipeId) Allocator.Error!void {
        const program = self.program;
        const static_descs = &program.static_descs;
        var order = try self.groupOrder(members, members[0]);
        defer self.allocator.free(order);
        var key: std.ArrayList(u8) = .empty;
        defer key.deinit(self.allocator);
        try self.groupKey(order, &key);
        var candidate_key: std.ArrayList(u8) = .empty;
        defer candidate_key.deinit(self.allocator);
        for (members[1..]) |head| {
            const candidate = try self.groupOrder(members, head);
            errdefer self.allocator.free(candidate);
            candidate_key.clearRetainingCapacity();
            try self.groupKey(candidate, &candidate_key);
            if (std.mem.order(u8, candidate_key.items, key.items) != .lt) {
                self.allocator.free(candidate);
                continue;
            }
            self.allocator.free(order);
            order = candidate;
            std.mem.swap(std.ArrayList(u8), &key, &candidate_key);
        }
        if (static_descs.group(key.items)) |words| {
            for (order, words) |member, member_word| self.words.items[@backingInt(member)] = member_word;
            return;
        }
        for (order) |member| switch (self.source.get(member)) {
            .callable => |callable| self.words.items[@backingInt(member)] = .{ .callable = try static_descs.reserveCallable(program.worker(callable.entry).proc, @intCast(callable.captures.len)) },
            .desc, .table => {},
            .input, .inherited, .scope_table, .args_desc, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => invariant("only callables, descriptors, and tables lead back to themselves"),
        };
        for (order) |member| switch (self.source.get(member)) {
            .desc => |desc| self.words.items[@backingInt(member)] = try self.descWord(desc.ty, desc.scoped, desc.substitute_inputs),
            .callable, .table, .input, .inherited, .scope_table, .args_desc, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => {},
        };
        // A table reads its creator's table, which can be a member too, so
        // each is evaluated once the members it reads are. No two tables read
        // each other: a table is keyed by its inputs.
        var tables_left: usize = 0;
        for (order) |member| switch (self.source.get(member)) {
            .table => tables_left += 1,
            .callable, .desc, .input, .inherited, .scope_table, .args_desc, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => {},
        };
        while (tables_left != 0) {
            const before = tables_left;
            for (order) |member| switch (self.source.get(member)) {
                .table => |table| {
                    if (self.words.items[@backingInt(member)] != null) continue;
                    const ready = for (table.inputs) |operand| switch (operand) {
                        .recipe => |id| if (self.words.items[@backingInt(self.source.resolve(id))] == null) break false,
                        .static => {},
                    } else true;
                    if (!ready) continue;
                    self.words.items[@backingInt(member)] = try self.evaluateOne(.{ .table = table });
                    tables_left -= 1;
                },
                .callable, .desc, .input, .inherited, .scope_table, .args_desc, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => {},
            };
            if (tables_left == before) invariant("the tables of a recipe group read one another");
        }
        for (order) |member| switch (self.source.get(member)) {
            .callable => |callable| {
                const words = try self.operandWords(callable.captures);
                defer self.allocator.free(words);
                try static_descs.fillCallable(self.words.items[@backingInt(member)].?.callable, program.worker(callable.entry).proc, words);
            },
            .desc, .table, .input, .inherited, .scope_table, .args_desc, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => {},
        };
        const words = try self.allocator.alloc(StaticDescs.CaptureWord, order.len);
        defer self.allocator.free(words);
        for (words, order) |*out, member| out.* = self.words.items[@backingInt(member)].?;
        try static_descs.putGroup(key.items, words);
    }

    /// The members of a group in the order a walk from `head` first reaches
    /// them through its own members, in operand order.
    fn groupOrder(self: *Evaluation, members: []const RecipeId, head: RecipeId) Allocator.Error![]RecipeId {
        var order: std.ArrayList(RecipeId) = .empty;
        errdefer order.deinit(self.allocator);
        var pending: std.ArrayList(RecipeId) = .empty;
        defer pending.deinit(self.allocator);
        var operands: std.ArrayList(Operand) = .empty;
        defer operands.deinit(self.allocator);
        try pending.append(self.allocator, head);
        while (pending.pop()) |id| {
            if (std.mem.findScalar(RecipeId, order.items, id) != null) continue;
            try order.append(self.allocator, id);
            operands.clearRetainingCapacity();
            try appendOperands(self.allocator, &operands, self.source.get(id));
            var index = operands.items.len;
            while (index > 0) {
                index -= 1;
                const next = switch (operands.items[index]) {
                    .recipe => |next| self.source.resolve(next),
                    .static => continue,
                };
                if (std.mem.findScalar(RecipeId, members, next) != null and std.mem.findScalar(RecipeId, order.items, next) == null) try pending.append(self.allocator, next);
            }
        }
        if (order.items.len != members.len) invariant("a recipe group's member does not reach every member");
        return try order.toOwnedSlice(self.allocator);
    }

    /// The content of the group `order`: each member's kind and fields, an
    /// operand inside the group by its position in `order`, any other by
    /// its word, and a type at this instantiation.
    fn groupKey(self: *Evaluation, order: []const RecipeId, key: *std.ArrayList(u8)) Allocator.Error!void {
        const allocator = self.allocator;
        const program = self.program;
        for (order) |member| {
            const recipe = self.source.get(member);
            try key.append(allocator, @backingInt(std.meta.activeTag(recipe)));
            switch (recipe) {
                .desc => |desc| {
                    var inst: Instance = if (desc.substitute_inputs) try self.instance(desc.ty, desc.scoped, false) else .{};
                    defer inst.deinit(allocator);
                    const bindings: lower.Bindings = .{ .sparse = &inst.bindings };
                    try static_descs_file.appendKeyWord(allocator, key, @backingInt(if (desc.substitute_inputs) try program.substituteIn(allocator, desc.ty, bindings) else desc.ty));
                    // The scopes of the variables it mentions are part of
                    // the descriptor.
                    try static_descs_file.appendKeyWord(allocator, key, @intCast(inst.variables.items.len));
                    for (inst.variables.items, inst.words.items) |variable, input| {
                        try static_descs_file.appendKeyWord(allocator, key, variable);
                        try static_descs_file.appendCaptureWordKey(allocator, key, input);
                    }
                    try static_descs_file.appendKeyWord(allocator, key, @intCast(desc.scoped.len));
                    for (desc.scoped) |override| {
                        try static_descs_file.appendKeyWord(allocator, key, @backingInt(if (desc.substitute_inputs) try program.substituteIn(allocator, override.nominal, bindings) else override.nominal));
                        for (override.methods) |method| {
                            if (method) |operand| try self.operandKey(order, operand, key) else try key.append(allocator, 2);
                        }
                    }
                },
                .callable => |callable| {
                    try static_descs_file.appendKeyWord(allocator, key, @backingInt(callable.entry));
                    try static_descs_file.appendKeyWord(allocator, key, @intCast(callable.captures.len));
                    for (callable.captures) |operand| try self.operandKey(order, operand, key);
                },
                .table => |table| {
                    try static_descs_file.appendKeyWord(allocator, key, @backingInt(table.worker));
                    try static_descs_file.appendKeyWord(allocator, key, @intCast(table.inputs.len));
                    for (table.inputs) |operand| try self.operandKey(order, operand, key);
                },
                .input, .inherited, .scope_table, .args_desc, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => invariant("only callables, descriptors, and tables lead back to themselves"),
            }
        }
    }

    fn operandKey(self: *Evaluation, order: []const RecipeId, operand: Operand, key: *std.ArrayList(u8)) Allocator.Error!void {
        switch (operand) {
            .recipe => |id| if (std.mem.findScalar(RecipeId, order, self.source.resolve(id))) |position| {
                try key.append(self.allocator, 0);
                return try static_descs_file.appendKeyWord(self.allocator, key, @intCast(position));
            },
            .static => {},
        }
        try key.append(self.allocator, 1);
        try static_descs_file.appendCaptureWordKey(self.allocator, key, self.operandWord(operand));
    }
};

/// Add `entry` to the scope entries `entries`, which hold each nominal type
/// once: an entry for a nominal type already there fills the methods that one
/// leaves out. Two scopes can build one override as distinct static
/// callables, as they can describe one type by distinct descriptors
/// (design.md "Names Blocks"), so overrides agree when each method
/// enters the same procedure, and the method already there is kept. They
/// also agree where one is a crash dictionary: nothing calls that method at
/// this type, and a body that composed the type over its own variables may
/// not have been able to tell (design.md "Type Descriptors").
fn mergeEntry(allocator: Allocator, program: *const lower.Program, entries: *std.ArrayList(StaticDescs.ScopedMethods), entry: StaticDescs.ScopedMethods) Allocator.Error!void {
    for (entries.items) |*existing| {
        if (existing.nominal != entry.nominal) continue;
        for (&existing.methods, entry.methods) |*known, given| {
            const word_ = given orelse continue;
            if (known.*) |known_word| {
                if (std.debug.runtime_safety and !overridesAgree(program, known_word, word_)) invariant("two override scopes give one nominal type different overrides");
            } else {
                known.* = word_;
            }
        }
        return;
    }
    try entries.append(allocator, entry);
}

fn overridesAgree(program: *const lower.Program, a: StaticDescs.CaptureWord, b: StaticDescs.CaptureWord) bool {
    if (StaticDescs.captureWordsEqual(a, b)) return true;
    return switch (a) {
        .callable => |a_node| switch (b) {
            .callable => |b_node| blk: {
                const a_proc = program.static_descs.callableProc(a_node);
                const b_proc = program.static_descs.callableProc(b_node);
                if (a_proc == b_proc) break :blk true;
                const crash = program.workers.items[@backingInt(program.worker_ids.get(.{ .crash_dictionary = .checked_error }) orelse break :blk false)].proc;
                break :blk a_proc == crash or b_proc == crash;
            },
            .desc, .scoped_desc, .table, .node, .zero, .int => false,
        },
        .desc, .scoped_desc, .table, .node, .zero, .int => false,
    };
}

fn hashWord(hasher: *std.hash.Wyhash, value: u32) void {
    hasher.update(std.mem.asBytes(&value));
}

fn hashRecipe(hasher: *std.hash.Wyhash, recipe: Recipe) void {
    hashWord(hasher, @backingInt(std.meta.activeTag(recipe)));
    switch (recipe) {
        .input, .inherited, .scope_table => |index| hashWord(hasher, index),
        .desc => |desc| {
            hashWord(hasher, @backingInt(desc.ty));
            hashWord(hasher, @intFromBool(desc.substitute_inputs));
            hashWord(hasher, @intCast(desc.scoped.len));
            for (desc.scoped) |override| {
                hashWord(hasher, @backingInt(override.nominal));
                for (override.methods) |method| {
                    hasher.update(&.{@intFromBool(method != null)});
                    if (method) |operand| hashOperand(hasher, operand);
                }
            }
        },
        .args_desc => |args| {
            hashWord(hasher, args.leading);
            hashWord(hasher, @intFromBool(args.capture_record));
            hashOperands(hasher, args.elems);
        },
        .callable => |callable| {
            hashWord(hasher, @backingInt(callable.entry));
            hashOperands(hasher, callable.captures);
        },
        .table => |table| {
            hashWord(hasher, @backingInt(table.worker));
            hashOperands(hasher, table.inputs);
        },
        .tag_index => |tag| {
            hashOperand(hasher, tag.desc);
            hashWord(hasher, @backingInt(tag.name));
        },
        .field_index => |field| {
            hashOperand(hasher, field.desc);
            hashWord(hasher, @backingInt(field.name));
        },
        .update_plan => |update| {
            hashOperand(hasher, update.base);
            hashOperand(hasher, update.result);
            hashWord(hasher, @intCast(update.names.len));
            for (update.names) |name| hashWord(hasher, @backingInt(name));
        },
        .adapt_plan => |plan| {
            hashOperand(hasher, plan.from);
            hashOperand(hasher, plan.to);
        },
        .names_block => |block| hashOperand(hasher, block.desc),
        .rest_desc => |rest| {
            hashOperand(hasher, rest.desc);
            hashWord(hasher, @intCast(rest.names.len));
            for (rest.names) |name| hashWord(hasher, @backingInt(name));
        },
    }
}

fn hashOperands(hasher: *std.hash.Wyhash, operands: []const Operand) void {
    hashWord(hasher, @intCast(operands.len));
    for (operands) |operand| hashOperand(hasher, operand);
}

fn hashOperand(hasher: *std.hash.Wyhash, operand: Operand) void {
    switch (operand) {
        .recipe => |id| {
            hashWord(hasher, 0);
            hashWord(hasher, @backingInt(id));
        },
        .static => |word| {
            hashWord(hasher, 1);
            StaticDescs.hashCaptureWord(hasher, word);
        },
    }
}

fn recipesEqual(a: Recipe, b: Recipe) bool {
    if (std.meta.activeTag(a) != std.meta.activeTag(b)) return false;
    return switch (a) {
        .input => |index| index == b.input,
        .inherited => |index| index == b.inherited,
        .scope_table => |levels| levels == b.scope_table,
        .desc => |desc| desc.ty == b.desc.ty and desc.substitute_inputs == b.desc.substitute_inputs and scopedEqual(desc.scoped, b.desc.scoped),
        .args_desc => |args| args.leading == b.args_desc.leading and args.capture_record == b.args_desc.capture_record and operandsEqual(args.elems, b.args_desc.elems),
        .callable => |callable| callable.entry == b.callable.entry and operandsEqual(callable.captures, b.callable.captures),
        .table => |table| table.worker == b.table.worker and operandsEqual(table.inputs, b.table.inputs),
        .tag_index => |tag| tag.name == b.tag_index.name and operandEqual(tag.desc, b.tag_index.desc),
        .field_index => |field| field.name == b.field_index.name and operandEqual(field.desc, b.field_index.desc),
        .update_plan => |update| operandEqual(update.base, b.update_plan.base) and operandEqual(update.result, b.update_plan.result) and std.mem.eql(NameId, update.names, b.update_plan.names),
        .adapt_plan => |plan| operandEqual(plan.from, b.adapt_plan.from) and operandEqual(plan.to, b.adapt_plan.to),
        .names_block => |block| operandEqual(block.desc, b.names_block.desc),
        .rest_desc => |rest| operandEqual(rest.desc, b.rest_desc.desc) and std.mem.eql(NameId, rest.names, b.rest_desc.names),
    };
}

fn scopedEqual(a: []const ScopedOverride, b: []const ScopedOverride) bool {
    if (a.len != b.len) return false;
    for (a, b) |left, right| {
        if (left.nominal != right.nominal) return false;
        for (left.methods, right.methods) |left_method, right_method| {
            if ((left_method == null) != (right_method == null)) return false;
            if (left_method) |operand| if (!operandEqual(operand, right_method.?)) return false;
        }
    }
    return true;
}

fn operandsEqual(a: []const Operand, b: []const Operand) bool {
    if (a.len != b.len) return false;
    for (a, b) |left, right| if (!operandEqual(left, right)) return false;
    return true;
}

fn operandEqual(a: Operand, b: Operand) bool {
    return switch (a) {
        .recipe => |id| b == .recipe and b.recipe == id,
        .static => |word| b == .static and StaticDescs.captureWordsEqual(word, b.static),
    };
}

test "recipes are interned by content, reserved ones included" {
    var recipes = Recipes.init(std.testing.allocator);
    defer recipes.deinit();
    const ty: TypeId = @fromBackingInt(7);
    const desc = try recipes.intern(.{ .desc = .{ .ty = ty } });
    try std.testing.expectEqual(desc, try recipes.intern(.{ .desc = .{ .ty = ty } }));
    const stored = try recipes.intern(.{ .desc = .{ .ty = ty, .substitute_inputs = false } });
    try std.testing.expect(stored != desc);
    try std.testing.expectEqual(stored, try recipes.intern(.{ .desc = .{ .ty = ty, .substitute_inputs = false } }));
    const input = try recipes.intern(.{ .input = 0 });
    const worker: WorkerId = @fromBackingInt(3);
    const table = try recipes.intern(.{ .table = .{ .worker = worker, .inputs = &.{ .{ .recipe = input }, .{ .recipe = desc } } } });
    try std.testing.expectEqual(table, try recipes.intern(.{ .table = .{ .worker = worker, .inputs = &.{ .{ .recipe = input }, .{ .recipe = desc } } } }));
    try std.testing.expect(table != try recipes.intern(.{ .table = .{ .worker = worker, .inputs = &.{ .{ .recipe = desc }, .{ .recipe = input } } } }));

    // A dictionary capturing itself: reserved, named by what it reaches,
    // then set.
    const head = try recipes.reserve();
    const inner = try recipes.intern(.{ .callable = .{ .entry = worker, .captures = &.{.{ .recipe = head }} } });
    try recipes.set(head, .{ .callable = .{ .entry = worker, .captures = &.{ .{ .recipe = inner }, .{ .static = .zero } } } });
    const other = try recipes.reserve();
    try recipes.set(other, .{ .callable = .{ .entry = worker, .captures = &.{ .{ .recipe = inner }, .{ .static = .zero } } } });
    // A reserved recipe given another's content is that recipe.
    try std.testing.expectEqual(head, recipes.resolve(other));
    try std.testing.expectEqual(head, recipes.resolve(head));
    const alias = try recipes.reserve();
    recipes.setSame(alias, other);
    try std.testing.expectEqual(head, recipes.resolve(alias));
    try std.testing.expectEqual(inner, recipes.get(alias).callable.captures[0].recipe);

    // A descriptor whose override captures it: reserved, then set.
    const nominal = try recipes.reserve();
    try std.testing.expect(recipes.peek(nominal) == null);
    const method = try recipes.intern(.{ .callable = .{ .entry = worker, .captures = &.{.{ .recipe = nominal }} } });
    try recipes.set(nominal, .{ .desc = .{ .ty = ty, .scoped = &.{.{ .nominal = ty, .methods = .{ null, null, .{ .recipe = method } } }} } });
    try std.testing.expectEqual(method, recipes.get(nominal).desc.scoped[0].methods[2].?.recipe);

    // The needs list holds what the slots reach, numbered by a walk from
    // them: the table, its input and descriptor, then the dictionary and
    // the callable it captures.
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    const needs = try recipes.needs(arena.allocator(), std.testing.allocator, 2, &.{ table, alias }, &.{});
    try std.testing.expectEqual(@as(u32, 4), needs.wordCount());
    try std.testing.expectEqual(@as(usize, 5), needs.recipes.len);
    try std.testing.expectEqual(@as(?RecipeId, null), needs.slotRecipe(1));
    const table_recipe = needs.slotRecipe(2) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(@as(u32, 0), @backingInt(table_recipe));
    try std.testing.expectEqual(@as(?RecipeId, @fromBackingInt(3)), needs.slotRecipe(3));
    try std.testing.expectEqual(@as(u32, 0), needs.recipes[1].input);
    try std.testing.expectEqual(@as(RecipeId, @fromBackingInt(3)), needs.recipes[4].callable.captures[0].recipe);
    try std.testing.expectEqual(@as(RecipeId, @fromBackingInt(4)), needs.recipes[3].callable.captures[0].recipe);
}

test "a cyclic group has the same words whichever member its evaluation enters by" {
    const allocator = std.testing.allocator;
    var test_program: lower.TestProgram = undefined;
    try test_program.init(allocator, .program);
    defer test_program.deinit();
    const program = test_program.program;

    const store = &program.result.store;
    const target = try store.addLocal(.{ .layout_idx = .u8 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = target } }, .test_fixture);
    const proc = try store.addProcSpec(.{ .name = .fromRaw(0), .identity = LIR.ProcIdentity.forTest(1), .args = .empty(), .frame_locals = try store.addLocalSpan(&.{target}), .body = .some(ret), .ret_layout = .u8 }, .none);
    // The evaluation reads a callable's worker for its procedure alone.
    const module = try program.modules.add(&test_program.view(1));
    const entry_id: WorkerId = @fromBackingInt(@intCast(program.workers.items.len));
    try program.workers.append(allocator, .{
        .key = .{ .structural = .is_eq },
        .proc = proc,
        .module = module,
        .scheme_vars = &.{},
        .dictionary_params = &.{},
        .params = &.{},
        .ret = try program.store.primitive(.u8),
    });

    // A dictionary capturing a table whose input is that dictionary.
    var recipes = Recipes.init(allocator);
    defer recipes.deinit();
    const callable = try recipes.reserve();
    const table = try recipes.intern(.{ .table = .{ .worker = @fromBackingInt(1), .inputs = &.{.{ .recipe = callable }} } });
    try recipes.set(callable, .{ .callable = .{ .entry = entry_id, .captures = &.{.{ .recipe = table }} } });

    var from_callable = Evaluation.init(program, .{ .building = &recipes }, &.{}, .{}, null);
    defer from_callable.deinit();
    const callable_word = try from_callable.word(callable);
    const table_word = try from_callable.word(table);

    var from_table = Evaluation.init(program, .{ .building = &recipes }, &.{}, .{}, null);
    defer from_table.deinit();
    try std.testing.expect(StaticDescs.captureWordsEqual(table_word, try from_table.word(table)));
    try std.testing.expect(StaticDescs.captureWordsEqual(callable_word, try from_table.word(callable)));
}

test "position and plan recipes evaluate to the instantiation's positions and plans" {
    const allocator = std.testing.allocator;
    var test_program: lower.TestProgram = undefined;
    try test_program.init(allocator, .program);
    defer test_program.deinit();
    const program = test_program.program;
    const store = &program.store;
    const desc_format = @import("boxy_runtime").desc;

    const number = try store.primitive(.u64);
    const text = try store.primitive(.str);
    const a = try store.internName("A");
    const b = try store.internName("B");
    const c = try store.internName("C");
    const narrow = try store.intern(.{ .tag_union = .{ .tags = &.{ .{ .name = a, .payloads = &.{} }, .{ .name = c, .payloads = &.{number} } }, .ext = null } });
    const wide = try store.intern(.{ .tag_union = .{ .tags = &.{ .{ .name = a, .payloads = &.{} }, .{ .name = b, .payloads = &.{} }, .{ .name = c, .payloads = &.{number} } }, .ext = null } });
    const x = try store.internName("x");
    const y = try store.internName("y");
    const record = try store.intern(.{ .record = .{ .fields = &.{
        .{ .name = x, .ty = number, .kind = .inline_slot },
        .{ .name = y, .ty = text, .kind = .inline_slot },
    }, .ext = null } });

    var recipes = Recipes.init(allocator);
    defer recipes.deinit();
    const input = try recipes.intern(.{ .input = 0 });
    // A position over a static descriptor, and one over the worker's
    // variable, whose instantiation is the wider union.
    const static_tag = try recipes.intern(.{ .tag_index = .{ .desc = .{ .static = .{ .desc = narrow } }, .name = c } });
    const input_tag = try recipes.intern(.{ .tag_index = .{ .desc = .{ .recipe = input }, .name = c } });
    const field = try recipes.intern(.{ .field_index = .{ .desc = .{ .static = .{ .desc = record } }, .name = y } });
    const update = try recipes.intern(.{ .update_plan = .{ .base = .{ .static = .{ .desc = record } }, .result = .{ .static = .{ .desc = record } }, .names = &.{y} } });
    const widen = try recipes.intern(.{ .adapt_plan = .{ .from = .{ .static = .{ .desc = narrow } }, .to = .{ .recipe = input } } });

    var evaluation = Evaluation.init(program, .{ .building = &recipes }, &.{.{ .desc = wide }}, InputLayout.flat(.{ .descs = 1 }), null);
    defer evaluation.deinit();
    try std.testing.expectEqual(@as(u32, 1), (try evaluation.word(static_tag)).int);
    try std.testing.expectEqual(@as(u32, 2), (try evaluation.word(input_tag)).int);
    try std.testing.expectEqual(@as(u32, 1), (try evaluation.word(field)).int);

    // The update takes `y` from its first value and copies `x` from the
    // base's slot for it.
    const update_node = program.static_descs.exports.items[(try evaluation.word(update)).node];
    const record_layout = program.result.layouts.getLayout(try program.layouts.layoutOf(record));
    const struct_idx = record_layout.getStruct().idx;
    for (0..2) |slot| {
        const entry = std.mem.readInt(u32, update_node.bytes[slot * 4 ..][0..4], .little);
        const semantic = program.result.layouts.getStructField(struct_idx, @intCast(slot)).index;
        if (semantic == 1) {
            try std.testing.expectEqual(desc_format.update_value_flag, entry);
        } else {
            try std.testing.expectEqual(@as(u32, @intCast(slot)), entry);
        }
    }

    // Widening `[A, C(U64)]` to `[A, B, C(U64)]` re-tags A to 0 and C to 2,
    // copying C's payload.
    const plan_node = program.static_descs.exports.items[(try evaluation.word(widen)).node];
    const plan_layout = desc_format.AdaptPlan.layout(.u64);
    try std.testing.expectEqual(@as(u8, @backingInt(desc_format.AdaptKind.retag)), plan_node.bytes[plan_layout.of(.kind)]);
    try std.testing.expectEqual(@as(u32, 2), std.mem.readInt(u32, plan_node.bytes[plan_layout.of(.count)..][0..4], .little));
    const entries_node = for (plan_node.relocations) |relocation| {
        if (relocation.offset == plan_layout.of(.entries)) break program.static_descs.exports.items[@backingInt(relocation.target.data_symbol)];
    } else return error.TestUnexpectedResult;
    const variant_layout = desc_format.AdaptVariant.layout(.u64);
    try std.testing.expectEqual(@backingInt(desc_format.TargetDiscriminant.of(0)), std.mem.readInt(u32, entries_node.bytes[variant_layout.of(.discriminant)..][0..4], .little));
    try std.testing.expectEqual(@backingInt(desc_format.TargetDiscriminant.of(2)), std.mem.readInt(u32, entries_node.bytes[variant_layout.size + variant_layout.of(.discriminant) ..][0..4], .little));
    // A has no payload plan; C's is a copy.
    try std.testing.expectEqual(@as(usize, 1), entries_node.relocations.len);
    try std.testing.expectEqual(variant_layout.size + variant_layout.of(.plan), entries_node.relocations[0].offset);
    const payload_plan = program.static_descs.exports.items[@backingInt(entries_node.relocations[0].target.data_symbol)];
    try std.testing.expectEqual(@as(u8, @backingInt(desc_format.AdaptKind.copy)), payload_plan.bytes[plan_layout.of(.kind)]);

    // A recipe over no input folds where it is lowered: a static position.
    var fold = Evaluation.init(program, .{ .building = &recipes }, &.{}, .{}, null);
    defer fold.deinit();
    try std.testing.expectEqual(@as(u32, 1), (try fold.word(static_tag)).int);
}

test "table words sit at consecutive pointer-sized offsets" {
    try std.testing.expectEqual(@as(u32, 0), entryOffset(0, 8));
    try std.testing.expectEqual(@as(u32, 24), entryOffset(3, 8));
    try std.testing.expectEqual(@as(u32, 12), entryOffset(3, 4));
}

test "a lambda's scope inputs are its own inputs or its creator's scope's" {
    // The creator's scope: two variables, one dictionary, one literal
    // argument. The lambda adds a variable, a dictionary and a literal
    // argument, which lead the creator's dictionaries and literal arguments.
    const layout: InputLayout = .{
        .scope_table = true,
        .inherited = .{ .descs = 2, .dicts = 1, .literals = 1 },
        .own = .{ .descs = 1, .dicts = 1, .literals = 1 },
    };
    try std.testing.expectEqual(@as(u32, 4), layout.inputCount());
    const expected = [_]InputLayout.Location{
        .{ .inherited = 0 }, .{ .inherited = 1 }, .{ .input = 1 },
        .{ .input = 2 },     .{ .inherited = 2 }, .{ .input = 3 },
        .{ .inherited = 3 },
    };
    for (expected, 0..) |location, index| try std.testing.expectEqual(location, layout.locate(@intCast(index)));
    try std.testing.expect(!layout.passesThrough());
    try std.testing.expect((InputLayout{ .scope_table = true, .inherited = .{ .descs = 3 } }).passesThrough());

    // A worker inheriting no scope reads every input from its own table.
    const flat = InputLayout.flat(.{ .descs = 1, .dicts = 1 });
    try std.testing.expectEqual(InputLayout.Location{ .input = 1 }, flat.locate(1));
}

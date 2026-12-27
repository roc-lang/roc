//! Which entries of the checker's lists name a variable of a type class
//! (design.md "Failures Are Looked Up, Not Searched For"). Finding what a
//! failure concerns costs what its own class holds, however many entries the
//! module's lists have. A list gets its entries when something first asks about
//! it, and what joins or leaves a class is followed only from then on
//! (`types.Store.trackClass`).

const std = @import("std");
const builtin = @import("builtin");
const collections = @import("collections");
const types_mod = @import("types");

const Allocator = std.mem.Allocator;
const Store = types_mod.Store;
const Var = types_mod.Var;
const ClassIdx = types_mod.store.ClassIdx;
const OptionalU32 = collections.OptionalU32;

const ClassEntries = @This();

/// The checker's list an entry is in, and which of its variables names it.
pub const List = enum {
    /// `Check.default_decided_records`, by the recorded variable.
    default_record,
    /// The same records, by the callable of each requirement they recorded.
    default_requirement,
    /// The literal nodes with a dispatch plan, by the plan's target.
    literal_target,
    /// The same nodes, by the callable of the conversion.
    literal_fn,
    /// `Check.retired_literal_dispatch_plans`, by the plan's target.
    retired_literal_target,
    /// The same plans, by the callable of the conversion.
    retired_literal_fn,
    /// `Check.instantiation_dispatchers`, by each callable they copied.
    instantiated_fn,
    /// `Check.instantiated_literal_conversion_uses`, by the copied callable.
    instantiated_literal_fn,
    /// `Check.instantiated_interpolation_owners`, by the copied callable.
    instantiated_interpolation_fn,
    /// The same owners, by the item type of the copy.
    instantiated_interpolation_item,
    /// `Check.open_numeral_literals`, by the callable of the conversion.
    open_numeral_fn,
    /// `Check.interpolation_part_numerals`, by the part's variable.
    interpolation_numeral,
    /// `ModuleEnv.for_loop_dispatch_plans`, by the callable of the `iter` or
    /// `stream` call on the operand.
    for_loop_fn,
    /// The callables a deferred dispatch queue held, each its own item.
    queued_fn,
    /// The callables whose rejection retires a scheme's requirement, each its
    /// own item.
    rejectable_fn,
};

const Entry = struct {
    var_: Var,
    list: List,
    item: u32,
    /// The entry's place in the chain of its class; none once it is removed.
    link: OptionalU32,
    /// Another entry naming `var_`.
    next_of_var: OptionalU32,
};
/// A place in a chain. It is empty once its entry has another.
const Link = struct { entry: u32, next: OptionalU32 };
const Chain = struct { first: OptionalU32 = .none, last: OptionalU32 = .none };
const Chains = std.EnumArray(List, Chain);

entries: std.ArrayListUnmanaged(Entry) = .empty,
links: std.ArrayListUnmanaged(Link) = .empty,
/// The entries of each class.
chains: std.AutoHashMapUnmanaged(ClassIdx, Chains) = .empty,
/// The latest entry naming each variable.
by_var: collections.DenseMapUnmanaged(Var, u32) = .empty,
/// The items of `rejectable_fn` whose class was rejected and that were not
/// taken yet.
rejected: std.ArrayListUnmanaged(u32) = .empty,
/// The entries whose class has to be looked up again.
moved: std.ArrayListUnmanaged(u32) = .empty,
/// How many entries were added, moved or looked at.
test_work: if (builtin.is_test) usize else void = if (builtin.is_test) 0 else {},

/// Free the index.
pub fn deinit(self: *ClassEntries, gpa: Allocator) void {
    self.entries.deinit(gpa);
    self.links.deinit(gpa);
    self.chains.deinit(gpa);
    self.by_var.deinit(gpa);
    self.rejected.deinit(gpa);
    self.moved.deinit(gpa);
}

inline fn work(self: *ClassEntries) void {
    if (builtin.is_test) self.test_work += 1;
}

/// Record that item `item` of `list` names `var_`, and return the entry. A class
/// may have the number of one that joined another, so what is recorded about
/// the earlier class is taken before the entry is placed.
pub fn add(self: *ClassEntries, gpa: Allocator, store: *Store, list: List, item: u32, var_: Var) Allocator.Error!u32 {
    try self.takeEvents(gpa, store);
    const entry: u32 = @intCast(self.entries.items.len);
    const latest = try self.by_var.getOrPut(gpa, var_);
    const next_of_var: OptionalU32 = if (latest.found_existing) .some(latest.value_ptr.*) else .none;
    latest.value_ptr.* = entry;
    try self.entries.append(gpa, .{ .var_ = var_, .list = list, .item = item, .link = .none, .next_of_var = next_of_var });
    try self.place(gpa, store, entry);
    return entry;
}

/// Forget an entry.
pub fn remove(self: *ClassEntries, entry: u32) void {
    self.entries.items[entry].link = .none;
}

/// Put an entry in the chain of its variable's class.
fn place(self: *ClassEntries, gpa: Allocator, store: *Store, entry: u32) Allocator.Error!void {
    self.work();
    const placed = &self.entries.items[entry];
    const resolved = store.resolveVar(placed.var_);
    if (placed.list == .rejectable_fn and resolved.desc.flags.static_dispatch_rejected) {
        placed.link = .none;
        return self.rejected.append(gpa, placed.item);
    }
    const link: u32 = @intCast(self.links.items.len);
    try self.links.append(gpa, .{ .entry = entry, .next = .none });
    placed.link = .some(link);
    const chains = try self.chains.getOrPutValue(gpa, resolved.desc_idx, .initFill(.{}));
    self.append(chains.value_ptr.getPtr(placed.list), .{ .first = .some(link), .last = .some(link) });
    try store.trackClass(.failures, resolved.desc_idx);
}

fn append(self: *ClassEntries, chain: *Chain, more: Chain) void {
    if (chain.last.get()) |last| {
        self.links.items[last].next = more.first;
    } else chain.first = more.first;
    if (more.last != .none) chain.last = more.last;
}

/// The entry at `link`, unless it was removed or has another place.
fn entryAt(self: *ClassEntries, link: u32) ?u32 {
    self.work();
    const entry = self.links.items[link].entry;
    return if (self.entries.items[entry].link == OptionalU32.some(link)) entry else null;
}

/// The entries of `list` that name a variable of `var_`'s class, in no
/// particular order.
pub fn ofClass(self: *ClassEntries, gpa: Allocator, store: *Store, list: List, var_: Var) Allocator.Error!ClassIterator {
    try self.takeEvents(gpa, store);
    const chains = self.chains.getPtr(store.resolveVar(var_).desc_idx) orelse return .{ .index = self, .next_link = .none };
    return .{ .index = self, .next_link = chains.get(list).first };
}

/// The entries of one list and class. Adding an entry leaves it valid.
pub const ClassIterator = struct {
    index: *ClassEntries,
    next_link: OptionalU32,

    pub fn next(self: *ClassIterator) ?Found {
        while (self.next_link.get()) |link| {
            self.next_link = self.index.links.items[link].next;
            const entry = self.index.entryAt(link) orelse continue;
            return .of(self.index, entry);
        }
        return null;
    }
};

/// An entry, with the variable that names its item.
pub const Found = struct {
    entry: u32,
    item: u32,
    occurrence: Var,

    fn of(index: *const ClassEntries, entry: u32) Found {
        const found = index.entries.items[entry];
        return .{ .entry = entry, .item = found.item, .occurrence = found.var_ };
    }
};

/// The entries of `list` that name exactly `var_`, latest first.
pub fn ofVar(self: *ClassEntries, list: List, var_: Var) VarIterator {
    return .{ .index = self, .list = list, .next_entry = if (self.by_var.get(var_)) |entry| .some(entry) else .none };
}

/// The entries of one list and variable. Adding an entry leaves it valid.
pub const VarIterator = struct {
    index: *ClassEntries,
    list: List,
    next_entry: OptionalU32,

    pub fn next(self: *VarIterator) ?Found {
        while (self.next_entry.get()) |entry| {
            self.index.work();
            const found = self.index.entries.items[entry];
            self.next_entry = found.next_of_var;
            if (found.list == self.list and found.link != .none) return .of(self.index, entry);
        }
        return null;
    }
};

/// Move the items of `rejectable_fn` whose class was rejected since the last
/// call into `out`. Each is given out once.
pub fn takeRejected(self: *ClassEntries, gpa: Allocator, store: *Store, out: *std.ArrayListUnmanaged(u32)) Allocator.Error!void {
    try self.takeEvents(gpa, store);
    try out.appendSlice(gpa, self.rejected.items);
    self.rejected.clearRetainingCapacity();
}

fn takeEvents(self: *ClassEntries, gpa: Allocator, store: *Store) Allocator.Error!void {
    const events = store.classEvents(.failures);
    if (events.len == 0) return;
    self.moved.clearRetainingCapacity();
    for (events) |event| {
        self.work();
        switch (event) {
            .changed, .rejected => {},
            .merged => |merge| {
                const joined = (self.chains.fetchRemove(merge.from) orelse continue).value;
                const chains = try self.chains.getOrPutValue(gpa, merge.into, .initFill(.{}));
                for (std.enums.values(List)) |list| self.append(chains.value_ptr.getPtr(list), joined.get(list));
            },
            .left => |left| if (left.occurrence) |occurrence| {
                var next = if (self.by_var.get(occurrence)) |entry| OptionalU32.some(entry) else .none;
                while (next.get()) |entry| {
                    next = self.entries.items[entry].next_of_var;
                    try self.unplace(gpa, entry);
                }
            } else try self.unplaceClass(gpa, left.class),
            .freed => |class| {
                try self.unplaceClass(gpa, class);
                _ = self.chains.remove(class);
            },
        }
    }
    // What a class gained is rejected with it, so this looks at the classes as
    // they are after every change.
    for (events) |event| {
        const class = switch (event) {
            .rejected => |class| class,
            .merged => |merge| merge.into,
            .changed, .left, .freed => continue,
        };
        const chains = self.chains.getPtr(class) orelse continue;
        const chain = chains.getPtr(.rejectable_fn);
        if (chain.first == .none or !store.varStaticDispatchRejected(store.classVar(class))) continue;
        var next = chain.first;
        while (next.get()) |link| {
            next = self.links.items[link].next;
            const entry = self.entryAt(link) orelse continue;
            self.remove(entry);
            try self.rejected.append(gpa, self.entries.items[entry].item);
        }
        chain.* = .{};
    }
    store.clearClassEvents(.failures);
    for (self.moved.items) |entry| try self.place(gpa, store, entry);
}

fn unplace(self: *ClassEntries, gpa: Allocator, entry: u32) Allocator.Error!void {
    self.work();
    if (self.entries.items[entry].link == .none) return;
    self.remove(entry);
    try self.moved.append(gpa, entry);
}

/// Any variable may have left `class`.
fn unplaceClass(self: *ClassEntries, gpa: Allocator, class: ClassIdx) Allocator.Error!void {
    const chains = self.chains.getPtr(class) orelse return;
    for (&chains.values) |*chain| {
        var next = chain.first;
        while (next.get()) |link| {
            next = self.links.items[link].next;
            if (self.entryAt(link)) |entry| try self.unplace(gpa, entry);
        }
        chain.* = .{};
    }
}

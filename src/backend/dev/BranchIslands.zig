//! Branch sites, veneers and branch islands: the bookkeeping the aarch64 and
//! arm32 `CodeGen` types share to route a branch whose target is out of reach.
//!
//! A branch whose target lies beyond the reach of its immediate goes to a
//! veneer instead: a few instructions that reach the whole image. Veneers are
//! grouped in islands behind a branch over them, so an island can sit at any
//! instruction boundary. Every branch site is registered when it is emitted:
//! `maybeEmitBranchIsland` gives open sites veneers before they age out of
//! direct reach of the emission point, and patching a site places a veneer on
//! demand when a target that is already known turns out to be far away.
//!
//! The host `CodeGen` supplies the instruction encodings (see `Methods`),
//! keeps a `State` in its `branches` field, and re-exports the functions it
//! needs as its own methods.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const SymbolTable = @import("SymbolTable.zig");

const Allocator = std.mem.Allocator;
const invariant = base.invariant;

/// The kind of branch at a site, which decides its encoding and reach.
pub const SiteKind = enum(u8) { jump, cond_jump, call, extern_call };

/// A branch that must reach its target, directly or through a veneer.
pub fn Site(comptime Condition: type) type {
    return struct {
        loc: usize,
        kind: SiteKind,
        /// The condition of a `cond_jump`.
        cond: ?Condition = null,
        /// Index of the site's `linked_function` relocation (`extern_call`).
        reloc_index: u32 = 0,
        veneer: ?usize = null,
        target: ?usize = null,
        /// The landing stub of the target, which the veneer branches to in
        /// its place.
        landing: ?usize = null,

        fn needsVeneer(self: @This()) bool {
            return self.target == null and self.veneer == null;
        }
    };
}

/// A landing pad and a direct branch to `target`, placed within reach of it:
/// where the veneer of a branch too far away for a direct one lands, so the
/// target itself needs no landing pad (design.md "Branch Target
/// Identification"). Only aarch64 has them.
pub const LandingStub = struct { stub: usize, target: usize };

/// A discarded branch site's veneer, and the landing stub it lands on.
const RetiredVeneer = struct { veneer: usize, landing: ?usize };

/// A site that was updated, and the buffer length at that moment.
pub const SiteLogEntry = struct { emitted: usize, index: u32 };

/// The stub a call to a linked symbol goes through.
pub const ExternStub = struct {
    call: usize,
    symbol: SymbolTable.Id,
    original_relocation: u32,
    /// Index of the stub's first relocation, which names its first
    /// instruction.
    address_relocation: usize,
};

/// The branch sites of one code buffer.
pub fn State(comptime Condition: type) type {
    return struct {
        const Self = @This();

        /// Every branch site emitted so far, in code order.
        sites: std.ArrayList(Site(Condition)) = .empty,
        /// Index into `sites` by the patch location's instruction word (see
        /// `instructionWord`).
        site_index: collections.DenseMapUnmanaged(u32, u32) = .empty,
        /// Logical calls survive retiring the placement-specific branch
        /// relocation.
        extern_stubs: std.ArrayList(ExternStub) = .empty,
        /// Finished bodies may discard branch worklists, but artifact capture
        /// still needs the exact in-body veneer reservations of their calls
        /// and jumps, by the branch's instruction word.
        retired_branch_veneers: collections.DenseMapUnmanaged(u32, RetiredVeneer) = .empty,
        /// Every landing stub in the buffer, in placement order.
        landing_stubs: std.ArrayList(LandingStub) = .empty,
        /// Every site whose location, veneer, or target was set, each with
        /// the buffer length at that moment, in the order they were set. A
        /// field is only ever set to an offset already emitted, so every site
        /// with a field inside a body appears at or after the first entry
        /// recorded once the buffer reached the body's start.
        site_log: std.ArrayList(SiteLogEntry) = .empty,
        /// The distinct sites a shift visits.
        shift_sites: std.ArrayList(u32) = .empty,
        /// Every site before this index is resolved or has a veneer.
        open_scan: u32 = 0,
        /// Open sites without a veneer.
        open_unveneered: usize = 0,
        /// Resolved sites kept since the last compaction.
        resolved: usize = 0,
        /// Direct reach assumed for island decisions; tests lower it.
        reach_limit: usize,

        pub fn init(reach_limit: usize) Self {
            return .{ .reach_limit = reach_limit };
        }

        pub fn deinit(self: *Self, allocator: Allocator) void {
            self.sites.deinit(allocator);
            self.site_index.deinit(allocator);
            self.extern_stubs.deinit(allocator);
            self.retired_branch_veneers.deinit(allocator);
            self.landing_stubs.deinit(allocator);
            self.site_log.deinit(allocator);
            self.shift_sites.deinit(allocator);
        }

        pub fn reset(self: *Self) void {
            self.sites.clearRetainingCapacity();
            self.site_index.clearRetainingCapacity();
            self.extern_stubs.clearRetainingCapacity();
            self.retired_branch_veneers.clearRetainingCapacity();
            self.landing_stubs.clearRetainingCapacity();
            self.site_log.clearRetainingCapacity();
            self.open_scan = 0;
            self.open_unveneered = 0;
            self.resolved = 0;
        }
    };
}

/// The branch-site methods for the code generator `Self`, which declares:
///
/// - `pcrel_veneer_bytes` and `extern_stub_bytes`, the size of each veneer.
/// - `open_site_bytes`, the most code any open site can still need within
///   its reach.
/// - `extern_call_relocation`, the relocation of a call to a linked symbol.
/// - `siteBranchLoc(site)`, the branch instruction that must reach the
///   target or the veneer.
/// - `branchEncodes(from, to)`, whether that instruction can hold the distance.
/// - `writeSiteBranch(site, to)`, which encodes it.
/// - `emitVeneerPlaceholder()` and `writeVeneer(veneer, to, landing)`, which
///   goes to the landing stub in place of `to` when there is one.
/// - `emitExternStubCode(symbol)`, which emits a stub and its relocations.
pub fn Methods(comptime Self: type, comptime Condition: type) type {
    return struct {
        const BranchSite = Site(Condition);

        fn veneerBytes(site: BranchSite) usize {
            return switch (site.kind) {
                .extern_call => Self.extern_stub_bytes,
                .jump, .cond_jump, .call => Self.pcrel_veneer_bytes,
            };
        }

        /// Room kept when deciding that a direct encoding fits, so a prologue
        /// prepended in front of a body afterwards (a few hundred bytes) can
        /// move the site without pushing the encoding out of reach: 1 MiB at
        /// aarch64's full reach, 256 KiB at arm32's.
        fn branchShiftMargin(self: *const Self) usize {
            return self.branches.reach_limit / 128;
        }

        /// Upper bound on the code emitted between two island checks: 16 MiB
        /// at aarch64's full reach, 4 MiB at arm32's.
        fn islandGapMargin(self: *const Self) usize {
            return self.branches.reach_limit / 8;
        }

        /// Whether a branch word at `from_loc` may be encoded directly.
        pub fn directReachable(self: *const Self, from_loc: usize, target_loc: usize) bool {
            const distance = if (target_loc >= from_loc) target_loc - from_loc else from_loc - target_loc;
            return distance < self.branches.reach_limit;
        }

        /// `directReachable` with room for the site to move later.
        pub fn directBranchFits(self: *const Self, from_loc: usize, target_loc: usize) bool {
            const distance = if (target_loc >= from_loc) target_loc - from_loc else from_loc - target_loc;
            return distance + branchShiftMargin(self) < self.branches.reach_limit;
        }

        /// The index of the instruction word at code offset `loc`, which keys
        /// the branch-site tables. Instructions are word aligned.
        fn instructionWord(loc: usize) ?u32 {
            std.debug.assert(loc % 4 == 0);
            return std.math.cast(u32, loc / 4);
        }

        /// `instructionWord` for a location being recorded.
        fn recordedInstructionWord(loc: usize) Allocator.Error!u32 {
            return instructionWord(loc) orelse error.OutOfMemory;
        }

        pub fn registerBranchSite(self: *Self, site: BranchSite) Allocator.Error!void {
            const index: u32 = @intCast(self.branches.sites.items.len);
            const word = try recordedInstructionWord(site.loc);
            try self.branches.sites.append(self.allocator, site);
            try self.branches.site_index.put(self.allocator, word, index);
            self.branches.open_unveneered += 1;
            try logBranchSite(self, index);
        }

        fn logBranchSite(self: *Self, index: u32) Allocator.Error!void {
            const emitted = self.emit.buf.items.len;
            const log = self.branches.site_log.items;
            std.debug.assert(log.len == 0 or log[log.len - 1].emitted <= emitted);
            try self.branches.site_log.append(self.allocator, .{ .emitted = emitted, .index = index });
        }

        fn branchSiteAt(self: *const Self, loc: usize) ?u32 {
            return self.branches.site_index.get(instructionWord(loc) orelse return null);
        }

        pub fn branchSiteIndex(self: *Self, loc: usize) u32 {
            return branchSiteAt(self, loc) orelse
                invariant("branch patch at 0x{x} names no registered branch site", .{loc});
        }

        /// Register a BL (`.call`) or B (`.jump`) inside assembled artifact
        /// bytes as an open branch site, so re-resolving it can route through
        /// a veneer exactly as a branch emitted here would.
        pub fn registerAssembledBranchSite(self: *Self, loc: usize, kind: SiteKind) Allocator.Error!void {
            std.debug.assert(kind == .call or kind == .jump);
            if (branchSiteAt(self, loc) != null) return;
            try registerBranchSite(self, .{ .loc = loc, .kind = kind });
        }

        /// Import the producer's exact reachable veneer reservation. A large
        /// body may put it far from its end, so it cannot be reconstructed at
        /// the consumer's current emission point.
        pub fn registerAssembledBranchVeneer(self: *Self, loc: usize, kind: SiteKind, veneer: ?usize) Allocator.Error!void {
            try registerAssembledBranchSite(self, loc, kind);
            if (veneer) |reserved| {
                const index = branchSiteIndex(self, loc);
                if (self.branches.sites.items[index].veneer == null) try attachVeneer(self, index, reserved);
            }
        }

        pub fn branchVeneer(self: *const Self, loc: usize) ?usize {
            if (branchSiteAt(self, loc)) |index| return self.branches.sites.items[index].veneer;
            return (retiredVeneer(self, loc) orelse return null).veneer;
        }

        /// The veneer the call or jump at `loc`, patched to `target_loc`, branches
        /// through, or null when it branches straight to its target: the
        /// choice `routeBranch` made.
        pub fn branchVeneerTaken(self: *const Self, loc: usize, target_loc: usize) ?usize {
            if (directReachable(self, loc, target_loc)) return null;
            return branchVeneer(self, loc).?;
        }

        /// The landing stub the veneer of the branch at `loc` lands on, when
        /// its target has one.
        pub fn branchLanding(self: *const Self, loc: usize) ?usize {
            if (branchSiteAt(self, loc)) |index| return self.branches.sites.items[index].landing;
            return (retiredVeneer(self, loc) orelse return null).landing;
        }

        fn retiredVeneer(self: *const Self, loc: usize) ?RetiredVeneer {
            return self.branches.retired_branch_veneers.get(instructionWord(loc) orelse return null);
        }

        /// Make the veneer of the branch at `loc`, if patching it needs
        /// one, land on `landing`, the landing stub of its target.
        pub fn setBranchLanding(self: *Self, loc: usize, landing: usize) void {
            const site = &self.branches.sites.items[branchSiteIndex(self, loc)];
            std.debug.assert(site.target == null);
            site.landing = landing;
        }

        /// Appended regions have no instruction-boundary callbacks. Reserve
        /// reachable islands before crossing that gap, using the real append
        /// length and the existing branch reach contract.
        pub fn prepareForAppend(self: *Self, byte_count: usize) Allocator.Error!void {
            const oldest = oldestOpenUnveneeredSite(self) orelse return;
            const age = self.currentOffset() - oldest.loc;
            if (age + byte_count + self.branches.open_unveneered * Self.open_site_bytes + islandGapMargin(self) + branchShiftMargin(self) < self.branches.reach_limit) return;
            var bytes: usize = 0;
            for (self.branches.sites.items) |site| {
                if (site.needsVeneer()) bytes += veneerBytes(site);
            }
            if (bytes == 0) return;
            assertSitesInCodeOrder(self);
            try self.emit.b(@intCast(4 + bytes));
            var index: u32 = 0;
            while (index < self.branches.sites.items.len) : (index += 1) {
                if (self.branches.sites.items[index].needsVeneer()) try placeVeneer(self, index);
            }
        }

        /// Register a BL to a linked symbol inside assembled artifact bytes,
        /// so a far image redirects it to a stub exactly as `emitExternCall`
        /// sites are.
        pub fn registerAssembledExternCall(self: *Self, loc: usize, reloc_index: u32) Allocator.Error!void {
            try registerBranchSite(self, .{ .loc = loc, .kind = .extern_call, .reloc_index = reloc_index });
        }

        /// Put the sites from index `first` on in code order: an assembled
        /// region registers its calls grouped by kind, and an island is placed
        /// in time only if the oldest open site comes first. These sites must
        /// all have been registered at one buffer length, with no island
        /// placed since, so the log still lists the same set at that length.
        pub fn orderSitesFrom(self: *Self, first: usize) void {
            const branches = &self.branches;
            std.debug.assert(branches.open_scan <= first);
            const sites = branches.sites.items;
            std.mem.sort(BranchSite, sites[first..], {}, struct {
                fn lessThan(_: void, a: BranchSite, b: BranchSite) bool {
                    return a.loc < b.loc;
                }
            }.lessThan);
            for (sites[first..], first..) |site, index| {
                branches.site_index.getPtr(instructionWord(site.loc).?).?.* = @intCast(index);
            }
            if (first > 0 and first < sites.len) std.debug.assert(sites[first - 1].loc < sites[first].loc);
        }

        /// Emit a BL whose target is not known yet (returns the patch location
        /// for `patchCall`).
        pub fn emitCallPlaceholder(self: *Self) Allocator.Error!usize {
            const patch_loc = self.currentOffset();
            try self.emit.bl(0);
            try registerBranchSite(self, .{ .loc = patch_loc, .kind = .call });
            return patch_loc;
        }

        /// Emit a BL to a linked symbol, recorded as a `linked_function`
        /// relocation and registered so a far image can redirect it to a stub.
        pub fn emitExternCall(self: *Self, symbol: SymbolTable.Id) Allocator.Error!void {
            const loc = self.currentOffset();
            try self.emit.bl(0);
            const reloc_index: u32 = @intCast(self.relocations.items.len);
            try self.relocations.append(self.allocator, .{ .linked_function = .{ .offset = @intCast(loc), .symbol = symbol, .kind = Self.extern_call_relocation } });
            try registerBranchSite(self, .{ .loc = loc, .kind = .extern_call, .reloc_index = reloc_index });
        }

        /// Call a target whose code offset is already known through a veneer
        /// placed right after the call. The call is a resolved branch site,
        /// which `shiftBranchSites` re-encodes.
        pub fn emitFarCall(self: *Self, target_loc: usize) Allocator.Error!void {
            const index = branchSiteIndex(self, try emitCallPlaceholder(self));
            const veneer = try veneerForSite(self, index);
            self.writeSiteBranch(self.branches.sites.items[index], veneer);
            self.writeVeneer(veneer, target_loc, null);
            try markBranchSiteResolved(self, index, target_loc);
        }

        /// Patch a call emitted by `emitCallPlaceholder`.
        pub fn patchCall(self: *Self, patch_loc: usize, target_loc: usize) Allocator.Error!void {
            const index = branchSiteIndex(self, patch_loc);
            if (builtin.mode == .debug and self.branches.sites.items[index].kind != .call) {
                invariant("patchCall called for a site at 0x{x} that is not a pending call", .{patch_loc});
            }
            try routeBranch(self, index, target_loc);
            try markBranchSiteResolved(self, index, target_loc);
        }

        /// Point the site's branch at `target_loc`, through its veneer when the
        /// target is out of direct reach.
        pub fn routeBranch(self: *Self, index: u32, target_loc: usize) Allocator.Error!void {
            const site = self.branches.sites.items[index];
            if (directReachable(self, Self.siteBranchLoc(site), target_loc)) {
                self.writeSiteBranch(site, target_loc);
                return;
            }
            const veneer = try veneerForSite(self, index);
            self.writeSiteBranch(site, veneer);
            self.writeVeneer(veneer, target_loc, site.landing);
        }

        pub fn markBranchSiteResolved(self: *Self, index: u32, target_loc: usize) Allocator.Error!void {
            const site = &self.branches.sites.items[index];
            if (site.target == null) {
                if (site.veneer == null) self.branches.open_unveneered -= 1;
                self.branches.resolved += 1;
            }
            site.target = target_loc;
            try logBranchSite(self, index);
        }

        fn veneerForSite(self: *Self, index: u32) Allocator.Error!usize {
            if (self.branches.sites.items[index].veneer) |veneer| return veneer;
            // An island of one, reachable because `maybeEmitBranchIsland`
            // keeps every open site within direct reach of the emission point.
            try self.emit.b(@intCast(4 + Self.pcrel_veneer_bytes));
            const veneer = self.currentOffset();
            try self.emitVeneerPlaceholder();
            try attachVeneer(self, index, veneer);
            return veneer;
        }

        /// Give an `extern_call` site a stub. The site's own branch
        /// relocation retires and its branch goes to the stub instead.
        fn emitExternStub(self: *Self, index: u32) Allocator.Error!void {
            const site = self.branches.sites.items[index];
            std.debug.assert(site.kind == .extern_call and site.veneer == null);
            const symbol = self.relocations.items[site.reloc_index].linked_function.symbol;
            const stub = self.currentOffset();
            const address_relocation = self.relocations.items.len;
            try self.emitExternStubCode(symbol);
            try self.branches.extern_stubs.append(self.allocator, .{
                .call = site.loc,
                .symbol = symbol,
                .original_relocation = site.reloc_index,
                .address_relocation = address_relocation,
            });
            self.relocations.items[site.reloc_index] = .retired;
            try attachVeneer(self, index, stub);
            self.writeSiteBranch(site, stub);
            try markBranchSiteResolved(self, index, stub);
        }

        fn placeVeneer(self: *Self, index: u32) Allocator.Error!void {
            if (self.branches.sites.items[index].kind == .extern_call) return emitExternStub(self, index);
            const veneer = self.currentOffset();
            try self.emitVeneerPlaceholder();
            try attachVeneer(self, index, veneer);
        }

        fn attachVeneer(self: *Self, index: u32, veneer: usize) Allocator.Error!void {
            const site = &self.branches.sites.items[index];
            std.debug.assert(site.veneer == null);
            if (builtin.mode == .debug) {
                if (!Self.branchEncodes(Self.siteBranchLoc(site.*), veneer)) {
                    invariant("branch site at 0x{x} cannot reach its veneer at 0x{x}", .{ site.loc, veneer });
                }
            }
            if (site.target == null) self.branches.open_unveneered -= 1;
            site.veneer = veneer;
            try logBranchSite(self, index);
        }

        fn islandNeeded(self: *const Self, oldest_loc: usize, open_count: usize, limit: usize) bool {
            const age = self.emit.buf.items.len - oldest_loc;
            return age + open_count * Self.open_site_bytes + islandGapMargin(self) + branchShiftMargin(self) >= limit;
        }

        fn oldestOpenUnveneeredSite(self: *Self) ?BranchSite {
            const items = self.branches.sites.items;
            while (self.branches.open_scan < items.len and !items[self.branches.open_scan].needsVeneer()) {
                self.branches.open_scan += 1;
            }
            if (self.branches.open_scan >= items.len) return null;
            return items[self.branches.open_scan];
        }

        /// Call at an instruction boundary, where a jump over an island keeps
        /// control flow intact. Emits an island once the oldest open site,
        /// plus a veneer for every open site and the code that may follow
        /// before the next check, would no longer be within direct reach.
        pub fn maybeEmitBranchIsland(self: *Self) Allocator.Error!void {
            if (self.branches.open_unveneered == 0) return;
            const oldest = oldestOpenUnveneeredSite(self) orelse return;
            if (!islandNeeded(self, oldest.loc, self.branches.open_unveneered, self.branches.reach_limit)) return;
            try emitBranchIsland(self);
        }

        /// An island is planned from the first open site on the list, which is
        /// the oldest only while the list is in code order.
        fn assertSitesInCodeOrder(self: *const Self) void {
            if (builtin.mode != .debug) return;
            const sites = self.branches.sites.items;
            for (sites[0 .. sites.len - 1], sites[1..]) |earlier, later| std.debug.assert(earlier.loc < later.loc);
        }

        fn emitBranchIsland(self: *Self) Allocator.Error!void {
            assertSitesInCodeOrder(self);
            // Sites are veneered oldest first until the rest sit within half
            // the reach, so consecutive islands do not chase each other
            // statement by statement.
            var count: usize = 0;
            var island_bytes: usize = 0;
            var remaining = self.branches.open_unveneered;
            var i = self.branches.open_scan;
            while (i < self.branches.sites.items.len) : (i += 1) {
                const site = self.branches.sites.items[i];
                if (!site.needsVeneer()) continue;
                if (!islandNeeded(self, site.loc, remaining, self.branches.reach_limit / 2)) break;
                count += 1;
                island_bytes += veneerBytes(site);
                remaining -= 1;
            }
            std.debug.assert(count > 0);

            try self.emit.b(@intCast(4 + island_bytes));
            i = self.branches.open_scan;
            var placed: usize = 0;
            while (placed < count) : (i += 1) {
                if (!self.branches.sites.items[i].needsVeneer()) continue;
                try placeVeneer(self, @intCast(i));
                placed += 1;
            }
        }

        /// Call once every instruction of the image is emitted. An image at
        /// least as long as the direct reach cannot rely on the linker or
        /// loader to reach linked symbols from every site, so every remaining
        /// direct BL to a linked symbol gets a stub here; every such site is
        /// still within reach of this point.
        pub fn finishImage(self: *Self) Allocator.Error!void {
            if (builtin.mode == .debug) {
                for (self.branches.sites.items) |site| {
                    if (site.kind != .extern_call and site.target == null) {
                        invariant("branch site at 0x{x} was never patched", .{site.loc});
                    }
                }
            }
            if (self.currentOffset() < self.branches.reach_limit) return;
            var island_bytes: usize = 0;
            for (self.branches.sites.items) |site| {
                if (site.kind == .extern_call and site.needsVeneer()) island_bytes += Self.extern_stub_bytes;
            }
            if (island_bytes == 0) return;
            try self.emit.b(@intCast(4 + island_bytes));
            var index: u32 = 0;
            while (index < self.branches.sites.items.len) : (index += 1) {
                const site = self.branches.sites.items[index];
                if (site.kind == .extern_call and site.needsVeneer()) try emitExternStub(self, index);
            }
        }

        /// The first stub placed at or after `offset`.
        fn firstExternStubAtOrAfter(self: *const Self, offset: usize) usize {
            const stubs = self.branches.extern_stubs.items;
            var low: usize = 0;
            var high: usize = stubs.len;
            while (low < high) {
                const mid = low + (high - low) / 2;
                if (self.relocations.items[stubs[mid].address_relocation].linked_data.offset < offset) low = mid + 1 else high = mid;
            }
            return low;
        }

        /// The body [body_start, body_end) at the end of the buffer moved
        /// forward by `delta` because a prologue was prepended in front of it.
        /// Moves the records of every site, veneer and resolved target inside
        /// it, and re-encodes a resolved veneered site whose parts ended up on
        /// different sides of the boundary. A target equal to `body_start`
        /// moves only for a jump inside the body: to a call, or from outside,
        /// that offset names the entry, which the prepended prologue now
        /// occupies.
        ///
        /// Only sites logged once the buffer reached `body_start`, and stubs
        /// placed at or after it, can have anything inside the body.
        pub fn shiftBranchSites(self: *Self, body_start: usize, body_end: usize, delta: usize) Allocator.Error!void {
            // Landing stubs belong to assembled images, whose procedures
            // are finished.
            const landing_stubs = self.branches.landing_stubs.items;
            std.debug.assert(landing_stubs.len == 0 or landing_stubs[landing_stubs.len - 1].stub < body_start);
            for (self.branches.extern_stubs.items[firstExternStubAtOrAfter(self, body_start)..]) |*stub| {
                if (stub.call >= body_start and stub.call < body_end) stub.call += delta;
            }
            const log = self.branches.site_log.items;
            var low: usize = 0;
            var high: usize = log.len;
            while (low < high) {
                const mid = low + (high - low) / 2;
                if (log[mid].emitted < body_start) low = mid + 1 else high = mid;
            }
            const visited = &self.branches.shift_sites;
            visited.clearRetainingCapacity();
            for (log[low..]) |entry| try visited.append(self.allocator, entry.index);
            std.mem.sort(u32, visited.items, {}, std.sort.asc(u32));
            var distinct: usize = 0;
            for (visited.items) |index| {
                if (distinct > 0 and visited.items[distinct - 1] == index) continue;
                visited.items[distinct] = index;
                distinct += 1;
            }
            visited.shrinkRetainingCapacity(distinct);

            const items = self.branches.sites.items;
            for (visited.items) |index| {
                const site = items[index];
                if (site.loc >= body_start and site.loc < body_end) _ = self.branches.site_index.remove(instructionWord(site.loc).?);
            }
            for (visited.items) |index| {
                const site = &items[index];
                const loc_moved = site.loc >= body_start and site.loc < body_end;
                if (loc_moved) {
                    site.loc += delta;
                    try self.branches.site_index.put(self.allocator, try recordedInstructionWord(site.loc), index);
                }
                var veneer_moved = false;
                if (site.veneer) |veneer| {
                    if (veneer >= body_start and veneer < body_end) {
                        site.veneer = veneer + delta;
                        veneer_moved = true;
                    }
                }
                var target_moved = false;
                if (site.target) |target_loc| {
                    const past_entry = target_loc > body_start or (target_loc == body_start and loc_moved and site.kind != .call);
                    if (past_entry and target_loc < body_end) {
                        site.target = target_loc + delta;
                        target_moved = true;
                    }
                }
                const target_loc = site.target orelse continue;
                if (site.veneer) |veneer| {
                    if (loc_moved != veneer_moved) self.writeSiteBranch(site.*, veneer);
                    if (veneer_moved != target_moved) self.writeVeneer(veneer, target_loc, site.landing);
                } else if (loc_moved != target_moved) {
                    invariant("resolved branch at 0x{x} straddles the shifted body [0x{x}, 0x{x})", .{ site.loc, body_start, body_end });
                }
            }
        }

        /// Drop resolved sites. Only valid where nothing can patch them again,
        /// which is between top-level procedures.
        pub fn compactBranchSites(self: *Self) Allocator.Error!void {
            // No body is open here, so no shift needs an earlier entry, and
            // the sites the log names are renumbered below.
            self.branches.site_log.clearRetainingCapacity();
            const items = self.branches.sites.items;
            if (self.branches.resolved < 4096 or self.branches.resolved * 2 < items.len) return;
            for (items) |site| {
                if (site.target != null and (site.kind == .call or site.kind == .jump)) {
                    if (site.veneer) |veneer| try self.branches.retired_branch_veneers.put(self.allocator, instructionWord(site.loc).?, .{ .veneer = veneer, .landing = site.landing });
                }
            }
            self.branches.site_index.clearRetainingCapacity();
            var kept: usize = 0;
            for (items) |site| {
                if (site.target != null) continue;
                items[kept] = site;
                try self.branches.site_index.put(self.allocator, instructionWord(site.loc).?, @intCast(kept));
                kept += 1;
            }
            self.branches.sites.shrinkRetainingCapacity(kept);
            self.branches.open_scan = 0;
            self.branches.resolved = 0;
        }
    };
}

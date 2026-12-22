//! The jumps a patch link writes into code it did not generate: a provide
//! window's jump to its entry wrapper, and an arm64 veneer that extends a
//! `B` or `BL` whose target lies beyond the instruction's 128 MiB reach.
//!
//! A veneer is `ADRP x16, target; ADD x16, x16, :lo12:target; BR x16`,
//! which reaches 4 GiB, the limit a link keeps the app region within. An
//! arm64 image with imports gets one veneer per import after its block; a
//! branch to an import the branch cannot reach goes through the import's
//! veneer instead. Only the Zig-compiled support image branches to imports
//! with `BL`; the dev backend reaches other images and the host through
//! page-relative stubs of its own.
const std = @import("std");
const base = @import("base");
const backend = @import("backend");

const UnitImage = backend.dev.UnitImage;

/// The bytes of one veneer.
pub const veneer_size: u64 = 12;

/// The most bytes a link may lay the host and the app's code and data over:
/// within it, every PC-relative reference between them reaches. On arm64
/// that is the 4 GiB of an `ADRP`'s pages; on x86_64 it is the 2 GiB a
/// `rel32` displacement reaches backward and, less one, forward.
pub fn maxSpan(arm64: bool) u64 {
    return if (arm64) 1 << 32 else 1 << 31;
}

/// Whether a `B` or `BL` at `site` reaches `target`.
pub fn branchReaches(site: u64, target: u64) bool {
    const delta = @as(i64, @intCast(target)) - @as(i64, @intCast(site));
    return delta & 3 == 0 and std.math.cast(i26, delta >> 2) != null;
}

/// Whether `import` needs a veneer: some reached atom of the image branches
/// to it. An import only unreached atoms name may resolve to an image the
/// link does not place.
pub fn importNeedsVeneer(view: UnitImage.View, import: UnitImage.Import, reached_atoms: []const bool) bool {
    for (view.importSites(import)) |site| {
        if (@as(UnitImage.SiteKind, @fromBackingInt(site.kind)) != .branch26) continue;
        if (if (site.atom.get()) |atom| reached_atoms[atom] else true) return true;
    }
    return false;
}

/// Write the veneer at `veneer_address` jumping to `target`. Returns false
/// when the target is beyond the veneer's 4 GiB reach.
pub fn writeVeneer(window: *[veneer_size]u8, veneer_address: u64, target: u64) bool {
    std.mem.writeInt(u32, window[0..4], adrp_x16, .little);
    std.mem.writeInt(u32, window[4..8], add_x16_x16, .little);
    std.mem.writeInt(u32, window[8..12], br_x16, .little);
    if (!UnitImage.applySite(window[0..4], .page21, @intCast(target), veneer_address)) return false;
    if (!UnitImage.applySite(window[4..8], .pageoff12, @intCast(target), veneer_address + 4)) unreachable; // an ADD takes any low bits
    return true;
}

/// Write a procedure window: a jump from `window_address` to `target`. On
/// x86_64 the window is `jmp rel32` and `int3`s; on arm64 it is `BTI c`,
/// `ADRP`, `ADD` and `BR x16`. The host may call a provided procedure
/// through a pointer, so the window starts with the landing pad Branch
/// Target Identification requires there (design.md "Branch Target
/// Identification"); the entry wrapper it jumps to has its own.
pub fn writeJump(arm64: bool, window: *[16]u8, window_address: u64, target: u64) void {
    if (!arm64) {
        window[0] = 0xe9;
        std.mem.writeInt(i32, window[1..5], @intCast(@as(i64, @intCast(target)) - @as(i64, @intCast(window_address + 5))), .little);
        @memset(window[5..], 0xcc);
        return;
    }
    std.mem.writeInt(u32, window[0..4], bti_c, .little);
    // The app region is within 4 GiB of the host.
    if (!writeVeneer(window[4..16], window_address + 4, target)) base.invariant("fast dev link invariant violated: a provide window cannot reach its procedure", .{});
}

const adrp_x16: u32 = 0x9000_0010;
const add_x16_x16: u32 = 0x9100_0210;
const br_x16: u32 = 0xd61f_0200;
const bti_c: u32 = 0xd503_245f;

test "a branch reaches 128 MiB either way, word aligned" {
    try std.testing.expect(branchReaches(0x1000, 0x1000 + (1 << 27) - 4));
    try std.testing.expect(!branchReaches(0x1000, 0x1000 + (1 << 27)));
    try std.testing.expect(branchReaches(0x1000_0000, 0x1000_0000 - (1 << 27)));
    try std.testing.expect(!branchReaches(0x1000, 0x1002));
}

test "a veneer and a procedure window jump to their targets" {
    var veneer: [veneer_size]u8 = undefined;
    try std.testing.expect(writeVeneer(&veneer, 0x1_4000_2000, 0x1_4001_0010));
    try std.testing.expect(!writeVeneer(&veneer, 0x1_4000_2000, 0x2_4001_0010));
    try std.testing.expect(writeVeneer(&veneer, 0x1_4000_2000, 0x1_4001_0010));
    // ADRP x16 to page 0x10000 from page 0x2000: 14 pages, immlo 2, immhi 3.
    try std.testing.expectEqual(adrp_x16 | (2 << 29) | (3 << 5), std.mem.readInt(u32, veneer[0..4], .little));
    try std.testing.expectEqual(add_x16_x16 | (0x10 << 10), std.mem.readInt(u32, veneer[4..8], .little));
    try std.testing.expectEqual(br_x16, std.mem.readInt(u32, veneer[8..12], .little));
    var window: [16]u8 = undefined;
    writeJump(true, &window, 0x1_4000_1ffc, 0x1_4001_0010);
    try std.testing.expectEqual(bti_c, std.mem.readInt(u32, window[0..4], .little));
    try std.testing.expectEqualSlices(u8, &veneer, window[4..16]);
    writeJump(false, &window, 0x1_4000_2000, 0x1_4001_0000);
    try std.testing.expectEqual(@as(u8, 0xe9), window[0]);
    try std.testing.expectEqual(@as(i32, 0x1_0000 - 0x2000 - 5), std.mem.readInt(i32, window[1..5], .little));
    try std.testing.expectEqual(@as(u8, 0xcc), window[5]);
}

test "a jump or veneer reaches across the widest span either way" {
    var window: [16]u8 = undefined;
    // x86_64: from the span's last window to its first byte, and from its
    // first window to its last byte.
    const low: u64 = 0x1_0000_0000;
    const x86_span = maxSpan(false);
    writeJump(false, &window, low + x86_span - 16, low);
    try std.testing.expectEqual(@as(i64, -@as(i64, @intCast(x86_span - 16 + 5))), std.mem.readInt(i32, window[1..5], .little));
    writeJump(false, &window, low, low + x86_span - 1);
    try std.testing.expectEqual(@as(i64, @intCast(x86_span - 1 - 5)), std.mem.readInt(i32, window[1..5], .little));
    // arm64: the same, a page apart from each end.
    const arm_span = maxSpan(true);
    var veneer: [veneer_size]u8 = undefined;
    try std.testing.expect(writeVeneer(&veneer, low + arm_span - 0x1000, low));
    try std.testing.expect(writeVeneer(&veneer, low, low + arm_span - 0x1000));
}

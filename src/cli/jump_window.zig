//! The jumps a patch link writes into code it did not generate: a provide
//! window's jump to its entry wrapper, and an arm64 veneer that extends a
//! `B` or `BL` whose target lies beyond the instruction's 128 MiB reach.
//!
//! A veneer is `ADRP x16, target; ADD x16, x16, :lo12:target; BR x16`,
//! which reaches 4 GiB, the limit a link keeps the app region within. An
//! arm64 image with imports gets one veneer per import beside its block; a
//! branch to an import the branch cannot reach goes through the import's
//! veneer instead. An image too large for its own branches to reach its
//! ends reaches its imports through page-relative stubs of its own.
//!
//! Where Branch Target Identification is in force, `BR` may only enter a
//! landing pad. A function without one is entered through a landing stub
//! near it (`writeLandingStub`), or by `RET x16`, which BTI does not check
//! (design.md "Branch Target Identification").
const std = @import("std");
const base = @import("base");
const backend = @import("backend");
const unit_walk = @import("unit_walk.zig");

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

/// The bytes of one landing stub.
pub const landing_stub_size: u64 = 8;

/// The bytes a `B` or `BL` reaches backward, and less one instruction
/// forward.
pub const branch_reach: u64 = 1 << 27;

/// Whether a `B` or `BL` at `site` reaches `target`.
pub fn branchReaches(site: u64, target: u64) bool {
    const delta = @as(i64, @intCast(target)) - @as(i64, @intCast(site));
    return delta & 3 == 0 and std.math.cast(i26, delta >> 2) != null;
}

/// The most bytes an arm64 image's code takes in a link beside the next
/// one's: its block, a veneer and a landing stub for each import, and the
/// page alignment around them.
pub fn codeSpan(view: UnitImage.View) u64 {
    return view.block().len + view.imports().len * (veneer_size + landing_stub_size) + 2 * UnitImage.page_size;
}

/// Whether a link of `images` places one copy of the code several of them
/// carry. An image's own branches have no veneers in a link, so an arm64
/// program whose code could span more than `reach` keeps each image's copy
/// beside the code that branches to it.
pub fn sharesCode(arm64: bool, images: []const unit_walk.ImageInput, reach: u64) bool {
    if (!arm64) return true;
    var span: u64 = 0;
    for (images) |image| span += codeSpan(image.view);
    return span < reach;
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

/// How a veneer may enter its target.
pub const Entry = enum {
    /// With `BR`: the target starts with a landing pad, or the program does
    /// not claim Branch Target Identification.
    checked,
    /// Only with `RET`, which Branch Target Identification does not check:
    /// the target has no landing pad.
    unmarked,
};

/// Whether code starting with `instruction` starts with the landing pad a
/// `BR x16` may enter at.
pub fn isLandingPad(instruction: *const [4]u8) bool {
    return std.mem.readInt(u32, instruction, .little) == bti_c;
}

/// Write the landing stub at `stub_address`: `BTI c` and a `B` to `target`,
/// which must be in its reach.
pub fn writeLandingStub(window: *[landing_stub_size]u8, stub_address: u64, target: u64) void {
    std.mem.writeInt(u32, window[0..4], bti_c, .little);
    std.mem.writeInt(u32, window[4..8], b_inst, .little);
    if (!UnitImage.applySite(window[4..8], .branch26, @intCast(target), stub_address + 4)) base.invariant("fast dev link invariant violated: a landing stub cannot reach its target", .{});
}

/// Write the veneer at `veneer_address` jumping to `target`. Returns false
/// when the target is beyond the veneer's 4 GiB reach.
pub fn writeVeneer(window: *[veneer_size]u8, veneer_address: u64, target: u64, entry: Entry) bool {
    std.mem.writeInt(u32, window[0..4], adrp_x16, .little);
    std.mem.writeInt(u32, window[4..8], add_x16_x16, .little);
    std.mem.writeInt(u32, window[8..12], switch (entry) {
        .checked => br_x16,
        .unmarked => ret_x16,
    }, .little);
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
    if (!writeVeneer(window[4..16], window_address + 4, target, .checked)) base.invariant("fast dev link invariant violated: a provide window cannot reach its procedure", .{});
}

const adrp_x16: u32 = 0x9000_0010;
const add_x16_x16: u32 = 0x9100_0210;
const br_x16: u32 = 0xd61f_0200;
const ret_x16: u32 = 0xd65f_0200;
const b_inst: u32 = 0x1400_0000;
const bti_c: u32 = 0xd503_245f;

test "a branch reaches 128 MiB either way, word aligned" {
    try std.testing.expect(branchReaches(0x1000, 0x1000 + (1 << 27) - 4));
    try std.testing.expect(!branchReaches(0x1000, 0x1000 + (1 << 27)));
    try std.testing.expect(branchReaches(0x1000_0000, 0x1000_0000 - (1 << 27)));
    try std.testing.expect(!branchReaches(0x1000, 0x1002));
}

test "a veneer and a procedure window jump to their targets" {
    var veneer: [veneer_size]u8 = undefined;
    try std.testing.expect(writeVeneer(&veneer, 0x1_4000_2000, 0x1_4001_0010, .checked));
    try std.testing.expect(!writeVeneer(&veneer, 0x1_4000_2000, 0x2_4001_0010, .checked));
    try std.testing.expect(writeVeneer(&veneer, 0x1_4000_2000, 0x1_4001_0010, .checked));
    // ADRP x16 to page 0x10000 from page 0x2000: 14 pages, immlo 2, immhi 3.
    try std.testing.expectEqual(adrp_x16 | (2 << 29) | (3 << 5), std.mem.readInt(u32, veneer[0..4], .little));
    try std.testing.expectEqual(add_x16_x16 | (0x10 << 10), std.mem.readInt(u32, veneer[4..8], .little));
    try std.testing.expectEqual(br_x16, std.mem.readInt(u32, veneer[8..12], .little));
    // A target without a landing pad is entered by the one register branch
    // BTI does not check.
    var unmarked: [veneer_size]u8 = undefined;
    try std.testing.expect(writeVeneer(&unmarked, 0x1_4000_2000, 0x1_4001_0010, .unmarked));
    try std.testing.expectEqualSlices(u8, veneer[0..8], unmarked[0..8]);
    try std.testing.expectEqual(ret_x16, std.mem.readInt(u32, unmarked[8..12], .little));
    var stub: [landing_stub_size]u8 = undefined;
    writeLandingStub(&stub, 0x1_4000_2000, 0x1_4000_1000);
    try std.testing.expect(isLandingPad(stub[0..4]));
    try std.testing.expect(!isLandingPad(stub[4..8]));
    try std.testing.expectEqual(b_inst | (0x3ff_ffff & ~@as(u32, 0x400)), std.mem.readInt(u32, stub[4..8], .little));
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
    try std.testing.expect(writeVeneer(&veneer, low + arm_span - 0x1000, low, .checked));
    try std.testing.expect(writeVeneer(&veneer, low, low + arm_span - 0x1000, .checked));
}

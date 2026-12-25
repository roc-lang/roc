//! ELF program properties (`.note.gnu.property`, `PT_GNU_PROPERTY`) as they
//! concern AArch64 Branch Target Identification (design.md "Branch Target
//! Identification"): the note an object claiming BTI carries, and the
//! search for the feature word in a note an object or executable carries.

const std = @import("std");

/// The section holding an object's program properties.
pub const section_name = ".note.gnu.property";
/// The section type of a note section.
pub const SHT_NOTE = 7;
/// The program header naming an executable's property note.
pub const PT_GNU_PROPERTY = 0x6474e553;
/// The note type of a GNU program property note.
pub const NT_GNU_PROPERTY_TYPE_0 = 5;
/// The property whose 32-bit word holds AArch64 features, ANDed across a
/// link's inputs.
pub const GNU_PROPERTY_AARCH64_FEATURE_1_AND = 0xc0000000;
/// The bit of that word claiming Branch Target Identification.
pub const GNU_PROPERTY_AARCH64_FEATURE_1_BTI = 1;

/// The `.note.gnu.property` contents of an ELF64 object whose code uses
/// Branch Target Identification: one `NT_GNU_PROPERTY_TYPE_0` note named
/// "GNU" holding `GNU_PROPERTY_AARCH64_FEATURE_1_AND` with the BTI bit, its
/// data padded to 8 bytes as ELFCLASS64 requires.
pub const bti_note: [32]u8 = blk: {
    var bytes: [32]u8 = @splat(0);
    std.mem.writeInt(u32, bytes[0..4], 4, .little); // n_namesz
    std.mem.writeInt(u32, bytes[4..8], 16, .little); // n_descsz
    std.mem.writeInt(u32, bytes[8..12], NT_GNU_PROPERTY_TYPE_0, .little);
    @memcpy(bytes[12..16], "GNU\x00");
    std.mem.writeInt(u32, bytes[16..20], GNU_PROPERTY_AARCH64_FEATURE_1_AND, .little); // pr_type
    std.mem.writeInt(u32, bytes[20..24], 4, .little); // pr_datasz
    std.mem.writeInt(u32, bytes[24..28], GNU_PROPERTY_AARCH64_FEATURE_1_BTI, .little);
    break :blk bytes;
};

/// Notes whose layout breaks the ELF64 note rules.
pub const Error = error{InvalidNote};

/// The offset in `notes`, the contents of an ELF64 property note section or
/// segment, of the `GNU_PROPERTY_AARCH64_FEATURE_1_AND` data word, or null
/// when the notes carry no such property.
pub fn aarch64FeatureWord(notes: []const u8) Error!?usize {
    var at: usize = 0;
    while (at < notes.len) {
        if (notes.len - at < 12) return error.InvalidNote;
        const namesz: usize = readU32(notes, at);
        const descsz: usize = readU32(notes, at + 4);
        const note_type = readU32(notes, at + 8);
        const name_start = at + 12;
        const desc_start = name_start + std.mem.alignForward(usize, namesz, 4);
        const desc_end = desc_start + descsz;
        if (desc_end > notes.len) return error.InvalidNote;
        if (note_type == NT_GNU_PROPERTY_TYPE_0 and std.mem.eql(u8, notes[name_start..][0..namesz], "GNU\x00")) {
            var property = desc_start;
            while (property < desc_end) {
                if (desc_end - property < 8) return error.InvalidNote;
                const pr_type = readU32(notes, property);
                const pr_datasz: usize = readU32(notes, property + 4);
                const data_start = property + 8;
                if (desc_end - data_start < pr_datasz) return error.InvalidNote;
                if (pr_type == GNU_PROPERTY_AARCH64_FEATURE_1_AND) {
                    if (pr_datasz < 4) return error.InvalidNote;
                    return data_start;
                }
                property = data_start + std.mem.alignForward(usize, pr_datasz, 8);
            }
        }
        at = std.mem.alignForward(usize, desc_end, 4);
    }
    return null;
}

/// Whether `notes` set `GNU_PROPERTY_AARCH64_FEATURE_1_BTI`.
pub fn claimsBti(notes: []const u8) Error!bool {
    const word = try aarch64FeatureWord(notes) orelse return false;
    return readU32(notes, word) & GNU_PROPERTY_AARCH64_FEATURE_1_BTI != 0;
}

fn readU32(bytes: []const u8, at: usize) u32 {
    return std.mem.readInt(u32, bytes[at..][0..4], .little);
}

test "the BTI note claims BTI and names its feature word" {
    try std.testing.expect(try claimsBti(&bti_note));
    try std.testing.expectEqual(@as(?usize, 24), try aarch64FeatureWord(&bti_note));
    var cleared = bti_note;
    std.mem.writeInt(u32, cleared[24..28], 0, .little);
    try std.testing.expect(!try claimsBti(&cleared));
    try std.testing.expect(!try claimsBti(&.{}));
    try std.testing.expectError(error.InvalidNote, claimsBti(bti_note[0..20]));
}

test "a feature word after another property is found" {
    // A GNU note with an x86 ISA property (8 bytes of data) then the AArch64
    // feature property.
    var bytes: [48]u8 = @splat(0);
    std.mem.writeInt(u32, bytes[0..4], 4, .little);
    std.mem.writeInt(u32, bytes[4..8], 32, .little);
    std.mem.writeInt(u32, bytes[8..12], NT_GNU_PROPERTY_TYPE_0, .little);
    @memcpy(bytes[12..16], "GNU\x00");
    std.mem.writeInt(u32, bytes[16..20], 0xc0008002, .little);
    std.mem.writeInt(u32, bytes[20..24], 8, .little);
    std.mem.writeInt(u32, bytes[32..36], GNU_PROPERTY_AARCH64_FEATURE_1_AND, .little);
    std.mem.writeInt(u32, bytes[36..40], 4, .little);
    std.mem.writeInt(u32, bytes[40..44], 3, .little);
    try std.testing.expectEqual(@as(?usize, 40), try aarch64FeatureWord(&bytes));
    try std.testing.expect(try claimsBti(&bytes));
}

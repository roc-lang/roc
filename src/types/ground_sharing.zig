//! Whether checking shares ground types between their uses (design.md "Shared
//! Ground Types").
//!
//! Sharing is a mechanism: a program's reports and types are the same without
//! it. A program that checks this claim declares
//! `pub const roc_switchable_ground_sharing = true` in its root source file and
//! can then turn sharing off. In every other program `enabled` is
//! comptime-known, so asking costs nothing.
//!
//! With sharing off, every use makes a full copy of its own at once: no class
//! is ever frozen, no declaration instance or expected-type copy is kept for a
//! later use, and no concrete dispatch or whole use is replayed. So that whole
//! uses are never replayed, their requirement callables are never deferred
//! either.

const root = @import("root");

const switchable = @hasDecl(root, "roc_switchable_ground_sharing") and root.roc_switchable_ground_sharing;

/// Each thread has its own setting, so programs can be checked side by side.
threadlocal var on = if (switchable) true else {};

/// Whether checking shares ground types.
pub inline fn enabled() bool {
    return if (switchable) on else true;
}

/// Turn sharing on or off for every module this thread starts checking
/// afterwards. Only a program that declares `roc_switchable_ground_sharing`
/// can call this, and only while the thread is checking no module.
pub fn setEnabled(value: bool) void {
    if (!switchable) @compileError("only a root source file that declares roc_switchable_ground_sharing can turn ground type sharing off");
    on = value;
}

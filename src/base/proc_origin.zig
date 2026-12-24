//! Who wrote the body of a procedure.

/// Who wrote the body of a procedure, recorded by the stage that creates it
/// and carried by every copy of it. Following a value of a recursive type
/// through compiler-written code must not use native stack in proportion to
/// the value's depth, so LIR keeps the waiting activations of such cycles on
/// a heap-backed stack (design.md "Heap Frames"). A recursion the program
/// itself wrote runs as written.
pub const ProcOrigin = enum(u8) {
    /// A module of the program.
    program,
    /// The Builtin module.
    builtin,
    /// The compiler, following the structure of a type: a derived parser,
    /// encoder, equality, hash or inspection, or a step of one.
    derived,
};

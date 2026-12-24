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
    /// The Builtin module, for a body that calls no methods of a caller's
    /// types.
    builtin,
    /// The Builtin module, for a body that calls methods of its type
    /// parameters (a `where` clause, or one its enclosing function has). A
    /// derived operation of a type reaches such a body as one of those
    /// methods, and its code may be lowered right into it.
    builtin_calling_methods,
    /// The compiler, following the structure of a type: a derived parser,
    /// encoder, equality, hash or inspection, or a step of one.
    derived,

    /// Whether the procedure may follow the structure of a type, so that a
    /// cycle through it descends into a value.
    pub fn followsStructure(self: ProcOrigin) bool {
        return switch (self) {
            .program, .builtin => false,
            .builtin_calling_methods, .derived => true,
        };
    }
};

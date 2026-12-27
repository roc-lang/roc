//! The records that name a Linux default-platform program's Roc functions in
//! its crash backtraces.
//!
//! The LLVM backend attaches a record to each function it compiles from a
//! procedure, as `pcsections` metadata. LLVM writes the record next to the
//! function's code, with the address range the code ends up with, and drops it
//! when it drops the function. The linker discards a record with its code and
//! concatenates the rest into one section. A record holds no address, so it
//! neither keeps a function alive nor costs a relocation.

/// The section the records are in. The linker defines the symbols
/// `__start_roc_proc_records` and `__stop_roc_proc_records` around a section
/// named by a C identifier.
pub const section_name = "roc_proc_records";
/// The symbol at the first record.
pub const section_start = "__start_" ++ section_name;
/// The symbol after the last record.
pub const section_end = "__stop_" ++ section_name;

/// Which of a procedure's functions a record describes.
pub const Role = enum(u32) {
    /// The function holding the procedure's body.
    body = 0,
    /// The function that unpacks an argument buffer and calls the body. Both
    /// are on the stack for one Roc call, unless LLVM inlined the body here.
    adapter = 1,
};

/// The code range LLVM writes at the start of a record.
pub const CodeRange = extern struct {
    /// The function's address, relative to this field.
    start: i32,
    size: u32,
};

/// What the backend says about a function, after its `CodeRange`. The bytes
/// of the name and then of the file follow. Nothing in a record is aligned.
pub const Fields = extern struct {
    /// The procedure's LIR id.
    proc: u32,
    role: Role,
    line: u32,
    column: u32,
    name_len: u32,
    file_len: u32,
};

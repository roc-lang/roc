//! Producer-owned identities of fusible `Builtin.List` combinators.
//!
//! Canonicalization stamps these on `Builtin.roc` definitions alongside CIR so
//! post-check passes (such as `monotype_lifted` list pipeline fusion) consume
//! explicit producer-authored identities instead of matching names or bodies.

/// Explicit identity of a `Builtin.List` combinator participating in list
/// pipeline fusion.
pub const BuiltinListOp = enum(u8) {
    none = 0,
    keep_if,
    drop_if,
    map,
    fold,
    count_if,
    any,
    all,
    len,

    /// Whether this combinator is a fusible intermediate list producer.
    pub fn isProducer(self: BuiltinListOp) bool {
        return switch (self) {
            .keep_if, .drop_if, .map => true,
            .none, .fold, .count_if, .any, .all, .len => false,
        };
    }

    /// Whether this combinator can consume a fused intermediate list.
    pub fn isConsumer(self: BuiltinListOp) bool {
        return switch (self) {
            .keep_if, .drop_if, .map, .fold, .count_if, .any, .all, .len => true,
            .none => false,
        };
    }
};

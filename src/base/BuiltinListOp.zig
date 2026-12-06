//! Producer-owned identities of fusible `Builtin.List` combinators.
//!
//! Canonicalization stamps these on `Builtin.roc` definitions alongside CIR so
//! post-check passes (such as `monotype_lifted` list pipeline fusion) consume
//! explicit producer-authored identities instead of matching names or bodies.

/// Explicit identity of a `Builtin.List` (or `Builtin.Str.join_with`)
/// combinator participating in list pipeline fusion.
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
    // Milestone 1: Try-filtering, indexed transforms/folds, search, numeric reductions.
    keep_oks,
    keep_errs,
    map_with_index,
    fold_with_index,
    find_first,
    sum,
    min,
    max,
    // Milestone 2: flattening, slicing, and generator producers.
    join_map,
    take_first,
    drop_first,
    repeat,
    // Milestone 3: string building consumer.
    str_join_with,
    // Milestone 4: Try-propagating and effectful (`!`) consumers.
    map_try,
    keep_if_try,
    fold_try,
    for_each_bang,
    map_try_bang,
    keep_if_try_bang,

    /// Whether this combinator is a root list generator (takes no input list).
    pub fn isRootProducer(self: BuiltinListOp) bool {
        return self == .repeat;
    }

    /// Whether this combinator is a fusible intermediate list producer.
    pub fn isProducer(self: BuiltinListOp) bool {
        return switch (self) {
            .keep_if, .drop_if, .map, .keep_oks, .keep_errs, .map_with_index, .join_map, .take_first, .drop_first => true,
            .none,
            .fold,
            .fold_with_index,
            .count_if,
            .any,
            .all,
            .len,
            .find_first,
            .sum,
            .min,
            .max,
            .repeat,
            .str_join_with,
            .map_try,
            .keep_if_try,
            .fold_try,
            .for_each_bang,
            .map_try_bang,
            .keep_if_try_bang,
            => false,
        };
    }

    /// Whether this combinator can consume a fused intermediate list.
    pub fn isConsumer(self: BuiltinListOp) bool {
        return switch (self) {
            .keep_if,
            .drop_if,
            .map,
            .keep_oks,
            .keep_errs,
            .map_with_index,
            .fold,
            .fold_with_index,
            .count_if,
            .any,
            .all,
            .len,
            .find_first,
            .sum,
            .min,
            .max,
            .join_map,
            .take_first,
            .drop_first,
            => true,
            .none,
            .repeat,
            .str_join_with,
            .map_try,
            .keep_if_try,
            .fold_try,
            .for_each_bang,
            .map_try_bang,
            .keep_if_try_bang,
            => false,
        };
    }
};

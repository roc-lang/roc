# Repro for https://github.com/roc-lang/roc/issues/13677: an `Ok` pattern
# meets a method call whose result type is known only once a string
# literal's type is defaulted. The pattern must wait for that method's `Try`
# result rather than closing its row to `[Ok(_)]` first, so each value below
# is decided by compile-time evaluation.
str = "1234,5678,9012"

Ok(ids) = str.split_on(",").map_try(U64.from_str)

maybe_ids = str.split_on(",").map_try(U64.from_str)

Ok(ids_again) = maybe_ids

first_byte = match "12".to_utf8().first() {
    Ok(n) => n
}

local_first_byte = |_| {
    Ok(n) = "12".to_utf8().first()
    n
}

local_ones = |_| {
    Ok(ones) = "1,2".split_on(",").map_try(|_| Ok(1.U8))
    ones
}

parse_ones = |suffix| {
    Ok(ones) = "1,2".concat(suffix).split_on(",").map_try(|_| Ok(1.U8))
    ones
}

expect ids == [1234.U64, 5678, 9012]
expect ids_again == [1234.U64, 5678, 9012]
expect first_byte == 49
expect local_first_byte({}) == 49
expect local_ones({}) == [1, 1]
expect parse_ones(",3") == [1, 1, 1]

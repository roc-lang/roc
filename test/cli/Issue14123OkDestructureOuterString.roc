# Repro for https://github.com/roc-lang/roc/issues/14123: a function matches
# only the `Ok` of a method result on an unannotated string defined outside it.
# Each value below is constant, so compile-time evaluation decides that its
# pattern matches, exactly as when the string is annotated `Str`.
str = "12"

first_byte = |_| {
    Ok(x) = str.to_utf8().first()
    x
}

nested = |k| {
    g = |_| {
        Ok(x) = str.to_utf8().first()
        x
    }
    g(k)
}

enclosing = |k| {
    s = "12"
    g = |_| {
        Ok(x) = s.to_utf8().first()
        x
    }
    g(k)
}

expect first_byte({}) == 49
expect nested({}) == 49
expect enclosing({}) == 49

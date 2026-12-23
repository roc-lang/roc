# `g`'s pattern names only `Ok`, so `g` returns only `Ok`, and the match that
# needs a `Bad` from it is a type mismatch.
outer = |s| {
    g = |_| {
        r = s.get()
        Ok(_) = r
        r
    }
    match g({}) {
        Ok(n) => n
        Bad => 0
    }
}

B := [B].{
    get : B -> [Ok(U8), Bad]
    get = |_| Bad
}

expect outer(B.B) == 0

# More of https://github.com/roc-lang/roc/issues/14123: values that depend on
# an unannotated string's method result, each checked and evaluated as when the
# string is annotated `Str`.
str = "12"

local = |_| {
    s = "12"
    Ok(x) = s.to_utf8().first()
    x
}

whole = |_| {
    r = str.to_utf8().first()
    Ok(_) = r
    r
}

method_on_result = |i| {
    r = str.to_utf8().get(i)
    n = match r { Ok(x) => x, Err(_) => 0 }
    if r.is_ok() n else 1
}

parse = |convert| match str.split_on(",").map_try(convert) {
    Ok(xs) => xs.len()
    Err(_) => 0
}

count_down = |n| if n == 0 count(n) else count_down(n - 1)

count = |n| if n > 5 count_down(n - 1) else str.count_utf8_bytes()

expect local({}) == 49
expect whole({}).is_ok()
expect method_on_result(0) == 49
expect method_on_result(9) == 1
expect parse(|_| Ok(1.U8)) == 1
expect parse(|_| Ok("a")) == 1
expect parse(|_| Err(Bad)) == 0
expect count_down(3.U64) == 2

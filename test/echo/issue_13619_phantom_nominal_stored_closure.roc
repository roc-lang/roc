# repro for https://github.com/roc-lang/roc/issues/13619
# `cells` holds a closure that a generic helper built over `Stored(tag)`,
# whose parameter the backing never mentions. The constant's stored closure
# keeps that parameter as a variable, and restoring it must not take the
# closure's type table for one that depends on runtime inputs.
Stored(tag) :: { st : U64 }

wrap : (w -> U64) -> (w -> U64)
wrap = |get| |w| get(w)

store : tag -> (Stored(tag) -> U64)
store = |_tag| wrap(|w| {
    { st } = w
    st
})

cells = store(Rows)

main! = |_args| {
    echo!(cells({ st: 42 }).to_str())
    Ok({})
}

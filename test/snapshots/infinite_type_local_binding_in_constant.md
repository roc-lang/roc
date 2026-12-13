# META
~~~ini
description=A cycle reported at a local binding inside a top-level constant's lambda also rejects the constant and every use of it, without reporting again
type=snippet
~~~
# SOURCE
~~~roc
d = Dict.empty().update(1.I64, |value| {
    before = value.ok_or(0)
    before + 1
})

n = d.len()
~~~

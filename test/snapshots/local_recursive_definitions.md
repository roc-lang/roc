# META
~~~ini
description=A local function defined by anything but a plain lambda, and a local value holding a function, may not refer to themselves
type=snippet
~~~
# SOURCE
~~~roc
same = |f| f

Thing := { call : {} -> [Again(Thing), Done] }

run = |x| {
    count = same(|n| if n == 0.U64 0.U64 else count(n - 1) + 1)
    thing : Thing
    thing = { call: |{}| Again(thing) }
    (count(x), thing)
}
~~~

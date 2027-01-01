# META
~~~ini
description=Records with $-prefixed field names evaluate, and the `var $name` field shorthand destructures them into vars that can be reassigned
type=repl
~~~
# SOURCE
~~~roc
» f = |n| { { var $foo, var $bar } = { $foo: 1, $bar: 2 }
    $foo = $foo + n
    $bar = $bar * $foo
    { $foo, $bar } }
» f(10)
» r = { $foo: 1, foo: 2 }
» r.$foo + r.foo
» { ..r, $foo: 3 }
~~~
# OUTPUT
assigned `f`
---
{ $bar: 22.0, $foo: 11.0 }
---
assigned `r`
---
3.0
---
{ $foo: 3.0, foo: 2.0 }
# PROBLEMS
NIL

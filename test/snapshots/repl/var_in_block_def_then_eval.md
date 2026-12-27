# META
~~~ini
description=Block with a local var assigned at top level, then evaluated (repro for https://github.com/roc-lang/roc/issues/13880: evaluating main segfaulted)
type=repl
~~~
# SOURCE
~~~roc
» main = {
    var $count = 0
    $count
}
» main
» x = 1
» x + main
~~~
# OUTPUT
assigned `main`
---
0.0
---
assigned `x`
---
1.0
# PROBLEMS
NIL

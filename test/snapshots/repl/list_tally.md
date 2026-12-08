# META
~~~ini
description=List.tally counts how many times each distinct item occurs, in order of first appearance
type=repl
~~~
# SOURCE
~~~roc
» List.tally(["a", "b", "a", "c", "a"])
» [3, 1, 3, 2].tally().to_list()
» List.tally(["a", "b", "a"]) == Dict.from_list([("b", 1), ("a", 2)])
» List.tally([Bool.True, Bool.False, Bool.True]).get(Bool.True)
~~~
# OUTPUT
Dict.from_list([("a", 3), ("b", 1), ("c", 1)])
---
[(3.0, 2), (1.0, 1), (2.0, 1)]
---
True
---
Ok(2)
# PROBLEMS
NIL

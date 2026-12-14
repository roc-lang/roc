# META
~~~ini
description=Try.join_map, Try.join_map!, and Try.join with Ok and Err variants
type=repl
~~~
# SOURCE
~~~roc
» Try.join_map(Try.Ok(4), |n| if (n > 0) Ok(n * 2) else Err(NotPositive))
» Try.join_map(Try.Ok(-4), |n| if (n > 0) Ok(n * 2) else Err(NotPositive))
» Try.join_map(Try.Err(Outer), |n| Ok(n * 2))
» Try.join_map!(Try.Ok(4), |n| Ok(n * 2))
» Try.join_map!(Try.Err(Outer), |n| Ok(n * 2))
» Try.join(Try.Ok(Try.Ok(5)))
» Try.join(Try.Ok(Try.Err(Inner)))
» Try.join(Try.Err(Outer))
» t = Try.Ok("a string long enough to be heap-allocated instead of stored inline")
» Try.join_map(t, |s| Ok(s))
» Try.join(Try.Ok(t))
» t
~~~
# OUTPUT
Ok(8.0)
---
Err(NotPositive)
---
Err(Outer)
---
Ok(8.0)
---
Err(Outer)
---
Ok(5.0)
---
Err(Inner)
---
Err(Outer)
---
assigned `t`
---
Ok("a string long enough to be heap-allocated instead of stored inline")
---
Ok("a string long enough to be heap-allocated instead of stored inline")
---
Ok("a string long enough to be heap-allocated instead of stored inline")
# PROBLEMS
NIL

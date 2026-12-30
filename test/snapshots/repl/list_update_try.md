# META
~~~ini
description=List.update_try and List.update! change one item or return an Err
type=repl
~~~
# SOURCE
~~~roc
» [[1.I64, 2], [3, 4]].update_try(1, |row| row.set(0, 9))
» [[1.I64, 2], [3, 4]].update_try(1, |row| row.set(5, 9))
» [1.I64, 2].update_try(0, |n| if n < 2 { Err(TooSmall) } else { Ok(n) })
» [1.I64, 2].update_try(2, |n| if n < 2 { Err(TooSmall) } else { Ok(n) })
» [1.I64, 2].update_try!(1, |n| if n < 2 { Err(TooSmall) } else { Ok(n * 10) })
» [1.I64, 2].update!(1, |n| n * 10)
» [1.I64, 2].update!(2, |n| n * 10)
» strings = ["a heap-allocated string long enough to not be stored inline"]
» strings.update_try(0, |s| if s.is_empty() { Ok(s) } else { Err(NotEmpty) })
» strings
~~~
# OUTPUT
Ok([[1, 2], [9, 4]])
---
Err(OutOfBounds)
---
Err(TooSmall)
---
Err(OutOfBounds)
---
Ok([1, 20])
---
Ok([1, 20])
---
Err(OutOfBounds)
---
assigned `strings`
---
Err(NotEmpty)
---
["a heap-allocated string long enough to not be stored inline"]
# PROBLEMS
NIL

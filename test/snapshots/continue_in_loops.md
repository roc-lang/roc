# META
~~~ini
description=continue in for and while loops, as a statement and as a match branch, and outside any loop
type=snippet
~~~
# SOURCE
~~~roc
skip_even : List(U64) -> U64
skip_even = |items| {
    var $sum = 0
    for item in items {
        if item % 2 == 0 {
            continue
        }
        $sum = $sum + item
    }
    $sum
}

count_kept : U64 -> U64
count_kept = |limit| {
    var $i = 0
    var $kept = 0
    while $i < limit {
        $i = $i + 1
        match $i % 4 {
            0 => continue
            _ => {}
        }
        $kept = $kept + 1
    }
    $kept
}

outside : U64 -> U64
outside = |n| {
    continue
    n
}
~~~

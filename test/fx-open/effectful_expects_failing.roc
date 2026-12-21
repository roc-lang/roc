app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout

main! = |_args| {
    Stdout.line!("main ran")
    Ok({})
}

next! = |n| {
    Stdout.line!("next after ${n.to_str()}")
    dbg n
    n + 1
}

expect! next!(1) == 2

expect! {
    x = next!(5)
    x == 7
}

expect! {
    Stdout.line!("about to crash")
    crash "boom"
}

expect! {
    xs : List(U64)
    xs = []
    Stdout.line!("looking for the first")
    first = xs.first()?
    first == 1
}

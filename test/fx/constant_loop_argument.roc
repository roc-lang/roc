app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout

# These functions call themselves in tail position with a constant for an
# argument that starts as a value the caller made, so the loop's variable holds
# counted data on its first time around and constant data after that.

fill : U64, List(U64) -> (List(U64), List(U64))
fill = |steps, list| if steps == 0 { (list, list) } else { fill(steps - 1, [0]) }

message : U64, Str -> Str
message = |steps, text| if steps == 0 { text } else { message(steps - 1, "a constant that is too long to be stored inline") }

# Recursive, so that its result is not known while compiling.
seven : U64 -> U64
seven = |n| if n > 7 { seven(n - 1) } else { n }

show! : U64, U64 => {}
show! = |n, steps| {
    (first, second) = fill(steps, [n, 8])
    longer = first.append(100)
    other = [n + 50, 60]
    Stdout.line!("${Str.inspect(second)} ${Str.inspect(longer)} ${Str.inspect(other)}")
}

main! = || {
    n = seven(20)
    show!(n, 0)
    show!(n, n)
    Stdout.line!(message(n - 7, "long enough to be on the heap ${n.to_str()}"))
}

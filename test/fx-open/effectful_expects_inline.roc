app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout

main! = |_args| Ok({})

check = |n| {
    expect n > 0
    n
}

expect! {
    Stdout.line!("printed by a passing expect")
    check(1) == 1
}

expect! {
    Stdout.line!("inner fails")
    check(0) == 0
}

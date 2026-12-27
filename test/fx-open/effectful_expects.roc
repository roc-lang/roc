app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout

main! = |_args| {
    Stdout.line!("main ran")
    Ok({})
}

greet! = |name| {
    Stdout.line!("hello ${name}")
    name.count_utf8_bytes()
}

expect 1 + 1 == 2

expect! greet!("effects") == 7

expect! {
    Stdout.line!("printed by a passing expect")
    count = greet!("again")
    count == 5
}

app [main!] { pf: platform "./platform/main.roc" }

import Hooks

first = |{}| {
    (s, _) = Hooks.pair
    s
}

main! = |_args| {
    if first({}) == "a" { Ok({}) } else { Err(Exit(1)) }
}

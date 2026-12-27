app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout

main! = || {
    Stdout.line!("main ran")
}

expect! {
    Stdout.line!("never runs")
    Bool.True
}

app [main!] { pf: platform "../../fx-open/platform/main.roc", dep: "./dep/main.roc" }

import pf.Stdout
import dep.Greet

helper = |name| Greet.hello(name)

main! = |_| {
    Stdout.line!(helper("main"))
    Ok({})
}

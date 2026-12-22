# repro for https://github.com/roc-lang/roc/issues/13647
app [main!] { pf: platform "./platform/main.roc" }
import Loop

value = Str.concat("a", "b")

main! = |_args| {
    _ = value
    Ok({})
}

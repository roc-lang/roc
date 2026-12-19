# repro for https://github.com/roc-lang/roc/issues/13647
app [main!] { pf: platform "./platform/main.roc" }
import Reader

value = Reader.read(5)

main! = |_args| {
    _ = value
    Ok({})
}

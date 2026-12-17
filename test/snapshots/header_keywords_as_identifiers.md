# META
~~~ini
description=Words that are keywords only in a module header are ordinary names everywhere else: as defs, lambda arguments, pattern bindings, record fields and field accessors
type=file
~~~
# SOURCE
~~~roc
app [main!] { pf: platform "../basic-cli/main.roc" }

targets = [1, 2, 3]

platform = "windows"

combine = |exposes, requires| exposes + requires

pick = |record| match record {
    { provides, app } => combine(provides, app)
}

rec = { app: 1, package: 2, packages: 3 }

main! = |_| {
    hosted = rec.package
    total = pick({ provides: 1, app: 2 })
    _ = (targets, platform, hosted, total, rec.app, rec.packages)
    {}
}
~~~

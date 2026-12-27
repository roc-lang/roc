# repro for https://github.com/roc-lang/roc/issues/11126
# `Missing.roc` does not exist: `roc run` must report that at the import and
# exit non-zero rather than crashing the compiler afterwards.
app [main!] { pf: platform "../../fx/platform/main.roc" }

import Missing

main! = || {}

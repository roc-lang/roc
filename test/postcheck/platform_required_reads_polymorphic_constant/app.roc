# repro for https://github.com/roc-lang/roc/issues/14023
# `cells` holds an empty list whose item type nothing decides, so it is a
# polymorphic constant. `main` reads it, and the platform reads `main`.
app [main] { pf: platform "platform/main.roc" }

import pf.Program

cells = { items: [], count: 1 }

main : Program(_)
main = Program.make(|| cells, |state| state.count + state.items.len())

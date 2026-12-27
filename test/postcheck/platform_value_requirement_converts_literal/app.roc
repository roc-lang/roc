app [main] { pf: platform "platform/main.roc" }

import pf.Program

cells = { items: [], count: 1 }

main : Program(_)
main = Program.make(|| cells, |_state| "hi")

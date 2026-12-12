# repro for https://github.com/roc-lang/roc/issues/13619
# `main` is a bare alias of a polymorphic constant. The platform requires it,
# so it has one type, and the platform's read of it builds.
app [main] { pf: platform "platform/main.roc" }

import pf.Program
import Mod

main : Program(_)
main = Mod.program

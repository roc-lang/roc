# Repro for https://github.com/roc-lang/roc/issues/13898
# A literal default declared in another module, omitted at a closed type and
# inside a generic function.
LiteralDefaultForeign :: [].{}

import PropsDep
import Sig

closed : PropsDep({})
closed = PropsDep.{}

make : {} -> PropsDep(ctx)
make = |_| PropsDep.{}

expect Sig.text(closed.title) == "Save"
expect Sig.text(make({}).title) == "Save"

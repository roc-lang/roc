app [make_glue] { pf: platform glue }

import pf.Types
import pf.File

unrelated : U64
unrelated = "not a number"

make_glue : List(Types) -> Try(List(File), Str)
make_glue = |_types_list| Ok([{ name: "out.txt", content: "generated" }])

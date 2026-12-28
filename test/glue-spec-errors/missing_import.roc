app [make_glue] { pf: platform glue }

import pf.Types
import pf.File
import Missing

make_glue : List(Types) -> Try(List(File), Str)
make_glue = |_types_list| Ok([{ name: "out.txt", content: "generated" }])

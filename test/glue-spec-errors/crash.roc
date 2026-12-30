app [make_glue] { pf: platform glue }

import pf.Types
import pf.File

make_glue : List(Types) -> Try(List(File), Str)
make_glue = |types_list| {
    dbg "before the crash"
    if types_list.len() > 0 {
        crash "the spec crashed"
    }
    Ok([{ name: "out.txt", content: "generated" }])
}

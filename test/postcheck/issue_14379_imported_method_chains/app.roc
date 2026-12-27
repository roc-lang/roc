app [main!] { pf: platform "../../fx/platform/main.roc" }

import pf.Stdout
import Lib
import Mid

Rows := { n : U8 }.{
	label = |r| "rows ${r.n.to_str()}"
	to_inspect = Lib.describe
	shown = Lib.render
}

local_inspect = |n| {
	Local := { n : U8 }.{
		to_inspect = Lib.plain
	}
	Str.inspect(Local.({ n: n }))
}

main! = || {
	x = Rows.({ n: 1 })
	t = Mid.make(7)
	Stdout.line!("${Str.inspect(x)} ${x.shown()} ${Str.inspect([x, x])} ${Str.inspect(t)} ${Str.inspect(t == t)} ${t.to_inspect()} ${local_inspect(3)}")
}

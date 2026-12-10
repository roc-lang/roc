app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Issue 13421: a call through a function value hands its record result to the
# caller owned, so the caller appends to the record's lists in place. Every
# list is preallocated, so mounting allocates nothing.
Block : { children : List(U32) }
Tx : { cmds : List(U8) }
Elem := [Element(List(Elem)), Site((Block, Tx -> (Block, Tx)))]

mount_site : Block, Tx -> (Block, Tx)
mount_site = |block, tx| (block, { cmds: tx.cmds.append(3) })

mount_other_site : Block, Tx -> (Block, Tx)
mount_other_site = |block, tx| (block, { cmds: tx.cmds.append(4) })

mount_elem : Block, Elem, Tx -> (Block, Tx)
mount_elem = |block, elem, tx| match elem {
	Element(kids) => kids.fold((block, tx), |(b, t), kid| mount_elem(b, kid, t))
	Site(mount) => {
		(b1, tx1) = mount(block, tx)
		({ children: b1.children.append(7) }, tx1)
	}
}

run! : Str => Str
run! = |input| {
	n = 100 + input.count_utf8_bytes()
	cell = if n > 1000000 Elem.Site(mount_other_site) else Elem.Site(mount_site)
	root = Elem.Element(List.repeat(cell, n))
	block = { children: List.with_capacity(n) }
	tx = { cmds: List.with_capacity(n) }
	start = Host.alloc_count!()
	(mounted, _) = mount_elem(block, root, tx)
	end = Host.alloc_count!()
	"children: ${mounted.children.len().to_str()}; allocations: ${(end - start).to_str()}"
}

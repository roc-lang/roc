app [main!] { pf: platform "./static-lib-platform/main.roc" }

# A dictionary held only by one box is moved into `edit` and back out. Once
# inserting key 0 has established capacity, removing it and inserting it again
# reuses the dictionary's lists, so each round allocates nothing beyond `edit`'s
# boxes: with a single holder, reinserting never copies the live entry set.
Entry : { path : List(U32), previous : U64, next : U64 }

Handle : Box(Dict(U64, Entry))

make : U64 -> Handle
make = |count| Box.box((1.U64..=count).iter().fold(Dict.empty(), |out, key| out.insert(key, { path: [1.U32, 2], previous: key - 1, next: key + 1 })))

edit : Handle, U8 -> Handle
edit = |boxed, kind| {
	dict = Box.unbox(boxed)
	Box.box(
		match kind {
			0 => dict.insert(0, { path: [1.U32, 2], previous: 0, next: 1 })
			1 => dict.remove(0)
			_ => dict.insert(1, { path: [2.U32, 1], previous: 1, next: 0 })
		},
	)
}

main! = |seed| {
	count = seed + 200
	var $held = edit(make(count), 0)
	var $round = 0
	while $round < 100 {
		$held = edit(edit($held, 1), 0)
		$round = $round + 1
	}
	if Box.unbox($held).len() == count + 1 "ok" else "bad"
}

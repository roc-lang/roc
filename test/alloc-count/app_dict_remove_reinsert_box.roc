app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# A dictionary held only by one box is moved into `edit` and back out. After
# the first insert has established capacity, removing key 0 and inserting it
# again must allocate the same number of bytes whether the dictionary holds 160
# or 16000 other entries: with a single holder, reinserting never copies the
# live entry set.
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

# Bytes requested by `edit(held, kind)`, plus the handle it returns.
measure! : Handle, U8 => (U64, Handle)
measure! = |held, kind| {
	before = Host.alloc_bytes!()
	next = edit(held, kind)
	(Host.alloc_bytes!() - before, next)
}

# Inserts key 0, removes it, and returns the bytes requested by inserting it
# again.
reinsert_bytes! : U64 => U64
reinsert_bytes! = |count| {
	(_, inserted) = measure!(make(count), 0)
	(_, removed) = measure!(inserted, 1)
	(bytes, reinserted) = measure!(removed, 0)
	if Box.unbox(reinserted).len() != count + 1 {
		crash "wrong length"
	}
	bytes
}

run! : Str => Str
run! = |input| {
	small = input.count_utf8_bytes() * 10
	large = small * 100
	small_bytes = reinsert_bytes!(small)
	large_bytes = reinsert_bytes!(large)
	"reinsert bytes equal: ${Str.inspect(small_bytes == large_bytes)} (${small_bytes.to_str()} for ${small.to_str()} entries, ${large_bytes.to_str()} for ${large.to_str()})"
}

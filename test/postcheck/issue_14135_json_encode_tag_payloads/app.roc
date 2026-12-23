app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/14135
# Each form encodes `count` tags that carry one payload and returns the size of
# the JSON. Form 0 nests them in each other; form 1 puts them side by side in a
# list. The encoder appends each tag to one output buffer in place, so the
# bytes it allocates grow no faster than `count`.
Chain := [End, Link(Chain)].{
	encoder_for : _
}

Item : [Empty, Byte(U8)]

nested : U64 -> U64
nested = |count| {
	var $chain = Chain.End
	var $i = 0.U64
	while $i < count {
		$chain = Chain.Link($chain)
		$i = $i + 1
	}
	Json.to_str($chain).count_utf8_bytes()
}

flat : U64 -> U64
flat = |count| {
	items : List(Item)
	items = List.repeat(Byte(1), count)
	Json.to_str(items).count_utf8_bytes()
}

probe : { count : U64, form : U64 } -> U64
probe = |{ count, form }| if form == 0 nested(count) else flat(count)

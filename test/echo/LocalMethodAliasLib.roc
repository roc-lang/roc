# Types whose methods are bound to functions of this module, one of them
# declared in a function that it leaves
LocalMethodAliasLib :: [].{
	shown : a -> Str where [a.num : a -> U8]
	shown = |x| "shown ${x.num().to_str()}"

	make = |n| {
		Local := { v : U8 }.{
			num = |l| l.v
			label = LocalMethodAliasLib.shown
			to_inspect = LocalMethodAliasLib.shown
		}
		Local.({ v: n })
	}

	Closed := [C(U8)].{
		is_eq = same_text
		to_hash = hash_text
		to_str = |Closed.C(n)| n.to_str()
	}

	closed : U8 -> Closed
	closed = |n| Closed.C(n)
}

same_text = |x, y| Json.to_str({ v: x.to_str() }) == Json.to_str({ v: y.to_str() })

hash_text = |x, hasher| Json.to_str({ v: x.to_str() }).to_hash(hasher)

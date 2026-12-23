# A type declared in a function that leaves it, whose methods are bound to
# functions of this module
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
}

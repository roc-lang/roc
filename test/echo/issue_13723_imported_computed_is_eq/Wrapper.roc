mk : List(a) -> (Wrapper.Wrap, a -> List(a))
mk = |items| |_w, x| List.append(items, x)

Wrapper :: [].{
	Wrap := [W].{
		wrap = mk([])
	}
}

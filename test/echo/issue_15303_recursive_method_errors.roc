# `go` calls itself, and every method it reaches passes on errors with `?`.
Scan := [Scan].{
	head = |_, items| if (items.len() == 9) Err(Long) else Ok(items.len())
	mid = |s, items| {
		n = s.head(items)?
		if (n == 8) Err(Odd) else Ok(n)
	}
	tail = |s, items| {
		n = s.mid(items)?
		if (n == 7) Err(Odd) else Ok(n)
	}
	go = |s, items| if (items.len() == 6) s.go(items.drop_first(1)) else s.tail(items)
}

main! = |_| {
	for items in [[1.U64], [1, 2, 3, 4, 5, 6], [1, 2, 3, 4, 5, 6, 7], [1, 2, 3, 4, 5, 6, 7, 8], [1, 2, 3, 4, 5, 6, 7, 8, 9]] {
		echo!("${Str.inspect(Scan.Scan.go(items))}\n")
	}
	Ok({})
}

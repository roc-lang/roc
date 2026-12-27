Box := { x : U64, y ?? 1.U64 }.{
	make = { x: 10 }.Box
}

read_y = |r| r.?y ?? 0
bump = |r| { ..r, x: r.x + 1 }

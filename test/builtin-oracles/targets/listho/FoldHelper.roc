FoldHelper :: [].{
	push : { out : List(U8), n : U64 }, Str -> { out : List(U8), n : U64 }
	push = |{ out, n }, item| { out: out.append((item.count_utf8_bytes() % 256).to_u8_wrap()), n: n + 1 }
}

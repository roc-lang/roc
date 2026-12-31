Uncounted :: [].{}

Format := [Default].{
	parse_u8 : Format, U64 -> Try({ value : U8, rest : U64 }, [Bad])
	parse_u8 = |_, rest| Ok({ value: 7, rest })

	parse_list_start : Format, U64 -> Try([Counted({ len : U64, rest : U64 }), Uncounted(U64)], [Bad])
	parse_list_start = |_, rest| Ok(Uncounted(rest))

	parse_list_next : Format, U64 -> Try([Item(U64), Done(U64)], [Bad])
	parse_list_next = |_, rest| Ok(Item(rest))

	parse_list_after_item : Format, U64 -> Try([Continue(U64), Done(U64)], [Bad])
	parse_list_after_item = |_, rest| Ok(Continue(rest))
}

parse : U64 -> Try({ value : List(U8), rest : U64 }, [Bad])
parse = |n| (List.parser_for(Format.Default))(n)

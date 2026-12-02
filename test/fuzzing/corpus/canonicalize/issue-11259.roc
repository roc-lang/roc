Tag := [Tag(Str)].{
	from_quote : Str -> Try(Tag, [BadQuotedBytes(Str)])
	from_quote =!|str| Ok(Tag(str))
}

single = "Roc".Tag

multi =
	\\line one
	\\line two
	.Tag

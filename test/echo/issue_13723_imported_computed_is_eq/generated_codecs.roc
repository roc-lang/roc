# repro for https://github.com/roc-lang/roc/issues/13723
#
# Computed methods in another module that carry `where` requirements, called by
# generated parsers and encoders: a nominal's own `encoder_for`/`parser_for`,
# a parameterized nominal's whose requirement the enclosing generic function
# supplies, and a format's `encode_str`.
import Codec

write : a -> Str where [a.label : a -> Str]
write = |value| Json.to_str({ item: Codec.Tagged.Tag(value), items: [Codec.Tagged.Tag(value)] })

read : Str -> Try({ item : Codec.Tagged(a) }, [InvalidJson(Str)]) where [a.from_label : Str -> a]
read = |text| Json.parse(text)

count_bytes : a -> Try(U64, []) where [a.encoder_for : Codec.Counter -> (a, U64 -> Try(U64, []))]
count_bytes = |value| {
	Shape : a
	Shape.encoder_for(Codec.Counter.Counter)(value, 0)
}

main! = |args| {
	token = if args.len() == 0 Codec.Token.Red else Codec.Token.Blue

	json = Json.to_str({ token, tokens: [token, Codec.Token.Blue] })
	parsed : Try({ token : Codec.Token, tokens : List(Codec.Token) }, [InvalidJson(Str)])
	parsed = Json.parse(json)
	again = match parsed {
		Ok(value) => Json.to_str(value)
		Err(_) => "parse failed"
	}

	generic = write(token)
	reread : Try({ item : Codec.Tagged(Codec.Token) }, [InvalidJson(Str)])
	reread = read(generic)
	generic_again = match reread {
		Ok({ item: Tag(value) }) => value.label()
		Err(_) => "parse failed"
	}

	names = { first: if args.len() == 0 "ab" else "abc", second: "c" }
	count = match count_bytes(names) {
		Ok(total) => total
	}

	echo!("${json} ${again} ${generic} ${generic_again} ${count.to_str()}")
	Ok({})
}

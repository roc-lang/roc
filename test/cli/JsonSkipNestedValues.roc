JsonSkipNestedValues :: [].{}

# The syntax of a JSON value that is skipped because the target record has no
# field for it: containers nested to any depth, and malformed containers.

skip_as : Str, Str -> Try({ a : U64 }, [InvalidJson(Str)])
skip_as = |skipped, after| Json.parse("{\"skip\":${skipped},\"a\":7${after}")

accepts : Str -> Bool
accepts = |skipped| skip_as(skipped, "}") == Ok({ a: 7 })

rejects : Str -> Bool
rejects = |skipped| skip_as(skipped, "}") == Err(InvalidJson("Invalid JSON"))

accepts_trailing_commas : Str -> Bool
accepts_trailing_commas = |skipped| {
	result : Try({ a : U64 }, [InvalidJson(Str)])
	result = Json.parse_trailing_commas("{\"skip\":${skipped},\"a\":7}")
	result == Ok({ a: 7 })
}

arrays : U64 -> Str
arrays = |depth| "${Str.repeat("[", depth)}1${Str.repeat("]", depth)}"

objects : U64 -> Str
objects = |depth| "${Str.repeat("{\"k\":", depth)}1${Str.repeat("}", depth)}"

# `depth` is the number of object-in-array pairs, so twice as many levels.
mixed : U64 -> Str
mixed = |depth| "${Str.repeat("[0,{\"k\" : ", depth)}[]${Str.repeat(" } , {}]", depth)}"

expect accepts("[]")
expect accepts("{}")
expect accepts("[ ]")
expect accepts(" { } ")
expect accepts("[[],{},[{}]]")
expect accepts("[1,\"]\",{\"}\":[true,null]},-2.5e3]")
expect accepts(" [ 1 , { \"a\" : [ ] , \"b\" : { } } ] ")
expect accepts("{\"a\\\"\":\"\\u00e9\\\"\",\"b\":[\"\\\\\"]}")

# Depths on both sides of every place where the open containers fill a word.
expect [1, 2, 62, 63, 64, 65, 125, 126, 127, 128, 129, 190, 1000].all(|depth| accepts(arrays(depth)))
expect [1, 2, 62, 63, 64, 65, 125, 126, 127, 128, 129, 190, 1000].all(|depth| accepts(objects(depth)))
expect [1, 2, 31, 32, 33, 62, 63, 64, 65, 500].all(|depth| accepts(mixed(depth)))

# Repeatedly crossing a word boundary.
expect accepts("${Str.repeat("[", 62)}${Str.repeat("[{\"k\":[]}],", 100)}0${Str.repeat("]", 62)}")

# The wrong closing byte, at the innermost and outermost levels.
expect rejects("[}")
expect rejects("{]")
expect rejects("[1}")
expect rejects("{\"k\":1]")
expect rejects("[{\"k\":1]}")
expect [1, 62, 63, 64, 65, 127].all(|depth| rejects("{\"k\":${arrays(depth)}]"))
expect [1, 62, 63, 64, 65, 127].all(|depth| rejects("[${objects(depth)}}"))
expect [1, 62, 63, 64, 65, 127].all(|depth| rejects("${arrays(depth)}]"))

expect rejects("[,1]")
expect rejects("[1,,2]")
expect rejects("[1 2]")
expect rejects("[1,]")
expect rejects("{,}")
expect rejects("{\"k\"}")
expect rejects("{\"k\":}")
expect rejects("{\"k\" 1}")
expect rejects("{\"k\":1,}")
expect rejects("{\"k\":1 \"j\":2}")
expect rejects("{\"k\":1,2}")
expect rejects("{k:1}")
expect rejects("[nul]")
expect rejects("[01]")

# Input that ends inside a skipped value.
expect {
	unfinished = |skipped| {
		result : Try({ a : U64 }, [InvalidJson(Str)])
		result = Json.parse("{\"skip\":${skipped}")
		result == Err(InvalidJson("Invalid JSON"))
	}
	["", " ", "[", "[1", "[1,", "{", "{\"k\"", "{\"k\":", "{\"k\":1", "{\"k\":1,", Str.repeat("[", 200)].all(unfinished)
}

expect {
	result : Try({ a : U64 }, [InvalidJson(Str)])
	result = Json.parse("{\"skip\":[\"abc")
	result == Err(InvalidJson("unterminated string"))
}
expect skip_as("{\"\\x\":1}", "}") == Err(InvalidJson("unknown escape character"))
expect skip_as("[\"a\nb\"]", "}") == Err(InvalidJson("unescaped control character in string"))

expect accepts_trailing_commas("[1,]")
expect accepts_trailing_commas("{\"k\":1 , }")
expect accepts_trailing_commas("[[1,],{\"k\":[2,],},]")
expect !accepts_trailing_commas("[,]")
expect !accepts_trailing_commas("[1,,]")
expect !accepts_trailing_commas("[1,}")

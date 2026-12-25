Issue13431ParsedTryWithTuplePayload :: [].{}

## repro for https://github.com/roc-lang/roc/issues/13431
## A builtin `Try` whose error is neither `[Null]` nor `[Missing]` is an
## ordinary tag union to its derived parser, and a tuple in either payload
## parses like a tuple anywhere else.

expect {
	parsed : Try(Try((I8, I8), [Leaf]), [InvalidJson(Str)])
	parsed = Json.parse("{\"Ok\":[1,2]}")
	parsed == Ok(Ok((1, 2)))
}

expect {
	parsed : Try(Try((I8, I8), [Leaf]), [InvalidJson(Str)])
	parsed = Json.parse("{\"Err\":\"Leaf\"}")
	parsed == Ok(Err(Leaf))
}

expect {
	parsed : Try(Try((I8, I8), [Leaf]), [InvalidJson(Str)])
	parsed = Json.parse("1")
	parsed.is_err()
}

# A tuple with the wrong number of elements is rejected.
expect {
	parsed : Try(Try((I8, I8), [Leaf]), [InvalidJson(Str)])
	parsed = Json.parse("{\"Ok\":[1,2,3]}")
	parsed.is_err()
}

expect {
	parsed : Try(Try(I8, [E((I8, I8))]), [InvalidJson(Str)])
	parsed = Json.parse("{\"Err\":{\"E\":[3,4]}}")
	parsed == Ok(Err(E((3, 4))))
}

expect {
	parsed : Try(List(Try((Str, Str), [Leaf, Other])), [InvalidJson(Str)])
	parsed = Json.parse("[{\"Ok\":[\"a\",\"b\"]},{\"Err\":\"Other\"}]")
	parsed == Ok([Ok(("a", "b")), Err(Other)])
}

expect {
	parsed : Try({ field : Try((I8, I8), [Leaf(Str)]) }, [InvalidJson(Str)])
	parsed = Json.parse("{\"field\":{\"Err\":{\"Leaf\":\"x\"}}}")
	parsed == Ok({ field: Err(Leaf("x")) })
}

expect {
	parsed : Try(Try(Try((I8, I8), [Leaf]), [Outer]), [InvalidJson(Str)])
	parsed = Json.parse("{\"Ok\":{\"Ok\":[5,6]}}")
	parsed == Ok(Ok(Ok((5, 6))))
}

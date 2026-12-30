# Recursive methods without annotations return constants whose types contain a
# record, and a constant passes a record and a tag through one.
empty = { s: "a", n: 3.U8 }

listed = [{ s: "a" }]

wrapped = Ok({ s: "a" })

Chain := [End, Link(Chain)].{
	items = |c| match c {
		End => empty
		Link(inner) => inner.items()
	}

	updated = |c| match c {
		End => { ..empty, s: "b" }
		Link(inner) => inner.updated()
	}

	list = |c| match c {
		End => listed
		Link(inner) => inner.list()
	}

	try_items = |c| match c {
		End => wrapped
		Link(inner) => inner.try_items()
	}

	keep = |c, x| match c {
		End => x
		Link(inner) => inner.keep(x)
	}
}

chain = Chain.Link(Chain.Link(Chain.End))

kept_record = chain.keep({ s: "kept" })

kept_tag = chain.keep(Red)

main! = |_args| {
	echo!("${Str.inspect(chain.items())}\n")
	echo!("${Str.inspect(chain.updated())}\n")
	echo!("${Str.inspect(chain.list())}\n")
	echo!("${Str.inspect(chain.try_items())}\n")
	echo!("${Str.inspect(kept_record)}\n")
	echo!("${Str.inspect(kept_tag)}\n")
	Ok({})
}

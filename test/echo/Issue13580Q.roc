Issue13580Q :: {}.{
	row.Readable : where [row.Json.Parseable([InvalidJson(Str)])]
	Prepared(out) :: { text : Str }.{
		text : Issue13580Q.Prepared(out) -> Str
		text = |Prepared.(p)| p.text
	}
	ready : (row -> out) -> Issue13580Q.Prepared(out) where [out.Issue13580Q.Readable]
	ready = |_f| Prepared.({ text: "rows" })
}

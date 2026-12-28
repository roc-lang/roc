BorrowedJoinParamAnchor :: [].{}

# The expect's failure report keeps `value` and `rest`, which borrow from
# `got`, in join parameters next to an owned copy of `got`; `got` must stay
# alive until the report reads them.
expect {
	items = ["5", "beta", "tail", "end"]
	got = if List.len(items) > 3 { Ok({ value: "x", rest: items }) } else { Err(0) }
	match got {
		Ok({ value, rest }) => value == "x" and List.len(rest) == 4
		Err(_) => Bool.False
	}
}

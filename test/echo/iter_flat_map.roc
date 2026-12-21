expect [1.U64, 2, 3].iter().flat_map(|n| (0..<n).iter()).collect() == [0, 0, 1, 0, 1, 2]

expect ["ab", "", "c"].iter().flat_map(|s| s.to_utf8().iter()).collect() == [97, 98, 99]

expect [].iter().flat_map(|n| (0.U64..<n).iter()).collect() == []

expect [0.U64, 0, 0].iter().flat_map(|n| (0..<n).iter()).collect() == []

expect [0.U64, 2, 0, 0, 1, 0].iter().flat_map(|n| (0..<n).iter()).collect() == [0, 1, 0]

# Both the outer and the inner iterators may skip.
expect [1.U64, 2, 3, 4].iter()
	.keep_if(|n| n.is_even())
	.flat_map(|n| (0..<n).iter().keep_if(|m| m > 0))
	.collect() == [1, 1, 2, 3]

expect [2.U64, 3].iter()
	.flat_map(|n| (0..<n).iter().flat_map(|m| Iter.single(m * n)))
	.collect() == [0, 2, 0, 3, 6]

# Only as many inner iterators are made as the consumer asks for.
expect Iter.custom(1.U64, Err(Unknown), |n| Ok((n, n + 1)))
	.flat_map(|n| (0..<n).iter())
	.take_first(4)
	.collect() == [0, 0, 1, 0]

expect [1.U64, 2].iter().flat_map(|n| (0..<n).iter()).len_if_known() == Err(Unknown)

expect [].iter().flat_map(|n| (0.U64..<n).iter()).len_if_known() == Ok(0)

expect [1.U64, 2].iter().concat([3, 4, 5].iter()).len_if_known() == Ok(5)

# The length stays exact after the first side of a concat is finished.
expect match [1.U64].iter().concat([2, 3, 4].iter()).drop_first(2).next() {
	One({ item, rest }) => item == 3 and rest.len_if_known() == Ok(1)
	Skip({ rest }) => rest.len_if_known() == Ok(2)
	Done => Bool.False
}

# A concat chain of runtime depth yields every item in order.
expect [1.U64, 0, 2, 3].fold([].iter(), |acc, n| acc.concat((0..<n).iter())).collect() == [0, 0, 1, 0, 1, 2]

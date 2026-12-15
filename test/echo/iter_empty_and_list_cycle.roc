empty_numbers : List(I64)
empty_numbers = []

empty_number_iter : () -> Iter(I64)
empty_number_iter = || Iter.empty()

expect
	match empty_number_iter().next() {
		Done => Bool.True
		_ => Bool.False
	}

expect empty_number_iter().len_if_known() == Ok(0)

expect empty_number_iter().collect() == empty_numbers

expect [1.I64, 2, 3].cycle().take_first(8).collect() == [1, 2, 3, 1, 2, 3, 1, 2]

expect [7.I64].cycle().take_first(3).collect() == [7, 7, 7]

expect empty_numbers.cycle().collect() == empty_numbers

expect empty_numbers.cycle().len_if_known() == Ok(0)

expect [1.I64, 2].cycle().len_if_known() == Err(Unknown)

expect [1.I64, 2].cycle().take_first(0).collect() == empty_numbers

expect [1.I64, 2, 3].cycle()
	.drop_first(2)
	.map(|number| number * 10)
	.keep_if(|number| number != 20)
	.take_first(5)
	.collect() == [30, 10, 30, 10, 30]

expect {
	first_word = "a".repeat(30)
	second_word = "b".repeat(30)

	[first_word, second_word].cycle().take_first(5).collect()
		== [first_word, second_word, first_word, second_word, first_word]
}

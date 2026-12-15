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

expect {
	first_word = "a".repeat(30)
	second_word = "b".repeat(30)
	words = [first_word, second_word]

	prefix = words.cycle().take_first(3).collect()

	prefix == [first_word, second_word, first_word]
		and words == [first_word, second_word]
}

expect {
	first_word = "a".repeat(30)
	second_word = "b".repeat(30)
	words = [first_word, second_word]

	prefix = words.cycle().take_first(1).collect()

	prefix == [first_word] and words == [first_word, second_word]
}

expect {
	numbers = [1.I64, 2, 3]
	cycled = numbers.cycle()
	doubled = numbers.map(|number| number * 2)

	cycled.take_first(5).collect() == [1, 2, 3, 1, 2]
		and doubled == [2, 4, 6]
}

expect {
	first_word = "a".repeat(30)
	second_word = "b".repeat(30)
	third_word = "c".repeat(30)
	words = [first_word, second_word]
	cycled = words.cycle()
	updated = words.set(0, third_word)

	cycled.take_first(3).collect() == [first_word, second_word, first_word]
		and updated == Ok([third_word, second_word])
}

expect {
	var $collected = []

	for number in [10.I64, 20, 30].cycle() {
		$collected = $collected.append(number)
		if $collected.len() == 5 {
			break
		}
	}

	$collected == [10, 20, 30, 10, 20]
}

expect {
	var $count = 0.I64

	for number in empty_number_iter() {
		$count = $count + number
	}

	$count == 0
}

expect
	match [10.I64, 20].cycle().next() {
		One({ item, rest }) => item == 10 and rest.len_if_known() == Err(Unknown)
		_ => Bool.False
	}

expect empty_number_iter().first() == Err(IterWasEmpty)

expect empty_number_iter()
	.concat([1.I64, 2].iter())
	.concat(empty_number_iter())
	.collect() == [1, 2]

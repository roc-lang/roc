# A failing expect prints the whole record it read a field of. The record's
# list is read only by the diagram, after the field the expect compares.

numbers_and_rest : Str -> { numbers : List(U64), word : [Found(U64), Missing] }
numbers_and_rest = |text| {
	var $numbers = []
	var $word = Missing
	for part in text.split_on(" ") {
		match U64.from_str(part) {
			Ok(n) => {
				$numbers = $numbers.append(n)
			}
			Err(_) => {
				$word = Found(part.count_utf8_bytes())
			}
		}
	}
	{ numbers: $numbers, word: $word }
}

expect numbers_and_rest("11 22 33 four").word == Found(5)

expect numbers_and_rest("five 44 55 66").word == Found(6)

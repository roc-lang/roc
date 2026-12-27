# repro for https://github.com/roc-lang/roc/issues/12886
#
# Under --specialize=no, stepping a uniquely owned iterator reuses the dying
# step closure's block, so each loop below makes the same number of
# allocations for 62 items as for 31. The CLI runner compares each pair of
# roots' `test-alloc` counts. The `for` loops step iterators bound to a local
# first: a loop over an iterator built in the loop itself steps no closures.
Issue12886IterRecycle := {}

numbers_31 : List(U64)
numbers_31 = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31]

numbers_62 : List(U64)
numbers_62 = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 35, 36, 37, 38, 39, 40, 41, 42, 43, 44, 45, 46, 47, 48, 49, 50, 51, 52, 53, 54, 55, 56, 57, 58, 59, 60, 61, 62]

text_31 : Str
text_31 = "this string has thirty-one byte"

text_62 : Str
text_62 = "this string is long enough to live on the heap, sixty-two byte"

# An adapter consumed by a builtin consumer.
map_fold : List(U64) -> U64
map_fold = |list| list.iter().map(|x| x + 1).fold(0, |total, x| total + x)

# A range.
for_range : U64 -> U64
for_range = |limit| {
	var $n = 0
	numbers = 0.U64..<limit
	for i in numbers {
		$n = $n + i
	}
	$n
}

# A string's bytes.
for_str_iter : Str -> U64
for_str_iter = |s| {
	var $n = 0
	bytes = Str.iter_utf8(s)
	for byte in bytes {
		$n = $n + byte.to_u64()
	}
	$n
}

# Stepping a list iterator by hand.
manual_list : Iter(U64) -> U64
manual_list = |iter| {
	var $iter = iter
	var $n = 0
	var $going = True
	while $going {
		match $iter.next() {
			Skip({ rest }) => {
				$iter = rest
			}
			One({ item, rest }) => {
				$n = $n + item
				$iter = rest
			}
			Done => {
				$going = False
			}
		}
	}
	$n
}

# The other adapters, chained.
adapters : List(U64) -> U64
adapters = |list|
	list.iter()
		.keep_if(|x| x > 1)
		.drop_if(|x| x == 5)
		.keep_oks(|x| if x == 7 Err(x) else Ok(x))
		.drop_first(1)
		.take_first(1000)
		.step_by(1)
		.with_index()
		.fold(0, |total, (index, x)| total + index + x)

# Roots 0 and 1.
expect map_fold(numbers_31) == 527
expect map_fold(numbers_62) == 2015

# Roots 2 and 3.
expect for_range(31) == 465
expect for_range(62) == 1891

# Roots 4 and 5.
expect for_str_iter(text_31) > 0
expect for_str_iter(text_62) > 0

# Roots 6 and 7.
expect manual_list(numbers_31.iter()) == 496
expect manual_list(numbers_62.iter()) == 1953

# Roots 8 and 9.
expect adapters(numbers_31) == 832
expect adapters(numbers_62) == 3591

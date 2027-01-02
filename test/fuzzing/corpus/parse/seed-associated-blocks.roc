Pair(a, b) := { first : a, second : b }.{
	Inner :: U64
	swap = |{ first, second }| { first: second, second: first }
}

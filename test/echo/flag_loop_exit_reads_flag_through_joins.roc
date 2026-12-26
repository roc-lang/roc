# A flag loop whose exit reads the flag only through two value joins: `pair`
# holds the flag in one arm, and `seen` reads its first field in one arm. The
# loop ends with the flag set, so each function returns `Bool.True`. Threading
# the `$done = Bool.True` edge straight to the exit would skip that write and
# return the flag's stale `Bool.False`.

Step : [Done, Next(U64)]

step : U64 -> Step
step = |left| if left == 0 { Done } else { Next(left - 1) }

flag_in_bool_pair : U64 -> Bool
flag_in_bool_pair = |n| {
	var $state = n
	var $done = Bool.False
	while !$done {
		match step($state) {
			Done => { $done = Bool.True }
			Next(next) => { $state = next }
		}
	}
	pair = if $state == 7 { (Bool.False, Bool.False) } else { ($done, Bool.False) }
	seen = if $state == 7 { Bool.False } else { pair.0 }
	seen
}

flag_beside_state : U64 -> Bool
flag_beside_state = |n| {
	var $state = n
	var $done = Bool.False
	while !$done {
		match step($state) {
			Done => { $done = Bool.True }
			Next(next) => { $state = next }
		}
	}
	pair = if $state == 7 { (Bool.False, $state) } else { ($done, $state) }
	seen = if $state == 7 { Bool.False } else { pair.0 }
	seen
}

main! = |args| {
	n = List.len(args)
	echo!("${Str.inspect(flag_in_bool_pair(n))} ${Str.inspect(flag_beside_state(n))}")
	Ok({})
}

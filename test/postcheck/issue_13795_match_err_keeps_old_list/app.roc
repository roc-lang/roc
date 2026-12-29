app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/13795
# Each loop builds a `Try` holding `$list.append($i)` and unwraps it back into
# `$list`, keeping the old list on `Err`. The host passes a `limit` past
# `count`, so every step is `Ok` and nothing else holds the list: every form
# appends in place, and `count` appends allocate a number of times that grows
# less than linearly in `count`.
fallback : U64, U64 -> U64
fallback = |count, limit| {
	var $list = []
	var $i = 0.U64
	while $i < count {
		appended : Try(List(U64), [Full])
		appended = if $i >= limit Err(Full) else Ok($list.append($i))
		$list = appended ?? $list
		$i = $i + 1
	}
	$list.len()
}

match_expression : U64, U64 -> U64
match_expression = |count, limit| {
	var $list = []
	var $i = 0.U64
	while $i < count {
		appended : Try(List(U64), [Full])
		appended = if $i >= limit Err(Full) else Ok($list.append($i))
		$list =
			match appended {
				Ok(grown) => grown
				Err(Full) => $list
			}
		$i = $i + 1
	}
	$list.len()
}

match_statement : U64, U64 -> U64
match_statement = |count, limit| {
	var $list = []
	var $i = 0.U64
	while $i < count {
		appended : Try(List(U64), [Full])
		appended = if $i >= limit Err(Full) else Ok($list.append($i))
		match appended {
			Ok(grown) => {
				$list = grown
			}
			Err(Full) => {}
		}
		$i = $i + 1
	}
	$list.len()
}

fallback_always_ok : U64 -> U64
fallback_always_ok = |count| {
	var $list = []
	var $i = 0.U64
	while $i < count {
		appended : Try(List(U64), [Full])
		appended = Ok($list.append($i))
		$list = appended ?? $list
		$i = $i + 1
	}
	$list.len()
}

probe : { count : U64, form : U64, limit : U64 } -> U64
probe = |{ count, form, limit }|
	if form == 0 fallback(count, limit)
	else if form == 1 match_expression(count, limit)
	else if form == 2 match_statement(count, limit)
	else fallback_always_ok(count)

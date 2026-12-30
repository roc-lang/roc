app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/15160
# Each `push_` function takes the inner list out of a list of lists and appends
# to it. The caller never uses the outer list again, so the inner list is
# uniquely owned at the append, which happens in place. The functions are
# recursive so that each stays a separate function under every lowering policy.
push_first : List(List(U64)), U64, U64 -> List(U64)
push_first = |lists, item, k|
	if k == 0 {
		match lists.first() {
			Ok(items) => items.append(item)
			Err(_) => []
		}
	} else {
		push_first(lists, item, k - 1)
	}

push_get : List(List(U64)), U64, U64 -> List(U64)
push_get = |lists, item, k|
	if k == 0 {
		match lists.get(0) {
			Ok(items) => items.append(item)
			Err(_) => []
		}
	} else {
		push_get(lists, item, k - 1)
	}

grow_first : List(List(U64)), U64 -> List(List(U64))
grow_first = |lists, n| if n == 0 lists else grow_first([push_first(lists, n, 1)], n - 1)

grow_get : List(List(U64)), U64 -> List(List(U64))
grow_get = |lists, n| if n == 0 lists else grow_get([push_get(lists, n, 1)], n - 1)

probe : { count : U64, form : U64 } -> U64
probe = |{ count, form }| {
	lists = if form == 0 grow_first([[]], count) else grow_get([[]], count)
	lists.fold(0, |sum, items| sum + items.len())
}

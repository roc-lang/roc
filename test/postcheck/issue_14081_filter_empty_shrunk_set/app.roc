app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/14081
# Each form filters the same empty collection `count` times while the
# collection stays in use. The collection has no entries, whether it started
# empty (`capacity == 0`) or reserved room and had its only entry filtered out,
# so no filter has anything to allocate.
# Each form returns the total length of every result, which is 0.
emptied_set : U64 -> Set(U64)
emptied_set = |capacity|
	if capacity == 0 {
		Set.empty()
	} else {
		Set.with_capacity(capacity).insert(1).intersection(Set.empty()).intersection(Set.empty())
	}

emptied_dict : U64 -> Dict(U64, U64)
emptied_dict = |capacity|
	if capacity == 0 {
		Dict.empty()
	} else {
		Dict.with_capacity(capacity).insert(1, 1).keep_if(|_| False).keep_if(|_| False)
	}

set_intersection : U64, U64 -> U64
set_intersection = |capacity, count| {
	set = emptied_set(capacity)
	var $total = 0.U64
	var $i = 0.U64
	while $i < count {
		$total = $total + set.intersection(Set.empty()).len()
		$i = $i + 1
	}
	$total + set.len()
}

set_difference : U64, U64 -> U64
set_difference = |capacity, count| {
	set = emptied_set(capacity)
	var $total = 0.U64
	var $i = 0.U64
	while $i < count {
		$total = $total + set.difference(Set.empty()).len()
		$i = $i + 1
	}
	$total + set.len()
}

set_keep_if : U64, U64 -> U64
set_keep_if = |capacity, count| {
	set = emptied_set(capacity)
	var $total = 0.U64
	var $i = 0.U64
	while $i < count {
		$total = $total + set.keep_if(|item| item > 0).len()
		$i = $i + 1
	}
	$total + set.len()
}

set_drop_if : U64, U64 -> U64
set_drop_if = |capacity, count| {
	set = emptied_set(capacity)
	var $total = 0.U64
	var $i = 0.U64
	while $i < count {
		$total = $total + set.drop_if(|item| item > 0).len()
		$i = $i + 1
	}
	$total + set.len()
}

dict_keep_if : U64, U64 -> U64
dict_keep_if = |capacity, count| {
	dict = emptied_dict(capacity)
	var $total = 0.U64
	var $i = 0.U64
	while $i < count {
		$total = $total + dict.keep_if(|(key, _)| key > 0).len()
		$i = $i + 1
	}
	$total + dict.len()
}

dict_drop_if : U64, U64 -> U64
dict_drop_if = |capacity, count| {
	dict = emptied_dict(capacity)
	var $total = 0.U64
	var $i = 0.U64
	while $i < count {
		$total = $total + dict.drop_if(|(key, _)| key > 0).len()
		$i = $i + 1
	}
	$total + dict.len()
}

probe : { capacity : U64, count : U64, form : U64 } -> U64
probe = |{ capacity, count, form }|
	if (form == 0) set_intersection(capacity, count)
	else if (form == 1) set_difference(capacity, count)
	else if (form == 2) set_keep_if(capacity, count)
	else if (form == 3) set_drop_if(capacity, count)
	else if (form == 4) dict_keep_if(capacity, count)
	else dict_drop_if(capacity, count)

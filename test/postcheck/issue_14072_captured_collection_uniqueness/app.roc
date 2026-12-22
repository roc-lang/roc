app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/14072
# Each `_captured` form makes the same update as its `_direct` form, inside a
# closure that captures the collection and an item of a type variable. The
# collection has room for one more item and nothing else holds it, so every
# form updates it in place.
run : (() -> result) -> result
run = |action| action()

list_direct : List(item), item -> List(item)
list_direct = |list, item| list.append(item)

list_captured : List(item), item -> List(item)
list_captured = |list, item| run(|| list.append(item))

set_direct : Set(item), item -> Set(item)
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
set_direct = |set, item| set.insert(item)

set_captured : Set(item), item -> Set(item)
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
set_captured = |set, item| run(|| set.insert(item))

build_list : U64 -> List(U64)
build_list = |count| {
	var $list = List.with_capacity(count + 1)
	var $i = 0.U64
	while $i < count {
		$list = $list.append($i)
		$i = $i + 1
	}
	$list
}

build_set : U64 -> Set(U64)
build_set = |count| {
	var $set = Set.with_capacity(count + 1)
	var $i = 0.U64
	while $i < count {
		$set = $set.insert($i)
		$i = $i + 1
	}
	$set
}

probe : { count : U64, form : U64 } -> U64
probe = |{ count, form }|
	if form == 0 list_direct(build_list(count), count).len()
	else if form == 1 list_captured(build_list(count), count).len()
	else if form == 2 set_direct(build_set(count), count).len()
	else set_captured(build_set(count), count).len()

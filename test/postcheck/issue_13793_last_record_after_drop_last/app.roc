app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/13793
# `append_to_last_group` binds the last record with `match groups.last()`,
# drops it with `drop_last(1)`, and appends a rebuilt record whose list is the
# bound record's list with one more element. Nothing else holds either list,
# so both appends happen in place and `n` calls allocate a number of times
# that grows less than linearly in n.
Group : { children : List(U64) }

append_to_last_group : List(Group), U64 -> List(Group)
append_to_last_group = |groups, child| {
	match groups.last() {
		Ok(group) => groups.drop_last(1).append({ children: group.children.append(child) })
		Err(ListWasEmpty) => groups
	}
}

probe : U64 -> U64
probe = |n| {
	var $groups = [{ children: [] }]
	var $i = 0.U64
	while $i < n {
		$groups = append_to_last_group($groups, $i)
		$i = $i + 1
	}
	match $groups.last() {
		Ok(group) => group.children.len()
		Err(ListWasEmpty) => 0
	}
}

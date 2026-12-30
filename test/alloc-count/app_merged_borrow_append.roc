app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# A value chosen by a branch holds a list on some paths only and stays live
# across an append to that list. On a path that did not choose the list, the
# list is still uniquely owned at the append and grows in place, so a
# pre-sized list appended to this way allocates nothing. On a path that did,
# the chosen value keeps the list as it was before the append.

# The chosen value is a closure, called with the grown list.
step_one_capture : List(U64), U64, U64 -> List(U64)
step_one_capture = |xs, i, every|
	(if i % every == every - 1 { |l| l.append(xs.len()) } else { |l| l })(xs.append(i))

# Each closure captures a list of its own.
# Under `--specialize=no` a closure chosen by a branch is a heap allocation, so
# there each step allocates the one closure it chose, and nothing for the list.
step_two_captures : List(U64), List(U64), U64, U64 -> List(U64)
step_two_captures = |xs, other, i, every|
	(if i % every == every - 1 { |l| l.append(xs.len()) } else { |l| if other.len() > 100 l.append(0) else l })(xs.append(i))

# The list is inside a record inside a tag.
step_record : List(U64), U64, U64 -> List(U64)
step_record = |xs, i, every| {
	kept = if i % every == every - 1 { Kept({ old: xs, at: i }) } else { Nothing }
	grown = xs.append(i)
	match kept {
		Kept(r) => grown.append(r.old.len() + r.at - i)
		Nothing => grown
	}
}

# Each tag holds a list of its own.
step_two_tags : List(U64), List(U64), U64, U64 -> List(U64)
step_two_tags = |xs, other, i, every| {
	kept = if i % every == every - 1 { Mine(xs) } else { Other(other) }
	grown = xs.append(i)
	match kept {
		Mine(old) => grown.append(old.len())
		Other(o) => if o.len() > 100 grown.append(0) else grown
	}
}

drive! : U64, (List(U64), U64 -> List(U64)) => (U64, U64)
drive! = |count, step| {
	var $xs = List.with_capacity(2 * count + 8)
	var $i = 0
	before = Host.alloc_count!()
	while $i < count {
		$xs = step($xs, $i)
		$i = $i + 1
	}
	allocs = Host.alloc_count!() - before
	var $sum = 0
	for x in $xs {
		$sum = $sum + x
	}
	(allocs, $sum)
}

run! : Str => Str
run! = |input| {
	seed = Str.count_utf8_bytes(input)
	count = 1000 + seed
	other = List.repeat(seed, 3 + seed)
	never = count + 1

	(a, _) = drive!(count, |xs, i| step_one_capture(xs, i, never))
	(b, _) = drive!(count, |xs, i| step_two_captures(xs, other, i, never))
	(c, _) = drive!(count, |xs, i| step_record(xs, i, never))
	(d, _) = drive!(count, |xs, i| step_two_tags(xs, other, i, never))

	# Every tenth step appends the length the list had before the step.
	(_, e) = drive!(1000, |xs, i| step_one_capture(xs, i, 10))
	(_, f) = drive!(1000, |xs, i| step_two_captures(xs, other, i, 10))
	(_, g) = drive!(1000, |xs, i| step_record(xs, i, 10))
	(_, h) = drive!(1000, |xs, i| step_two_tags(xs, other, i, 10))

	"allocations: ${a.to_str()} ${b.to_str()} ${c.to_str()} ${d.to_str()}, sums: ${e.to_str()} ${f.to_str()} ${g.to_str()} ${h.to_str()}"
}

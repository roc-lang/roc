# Edge cases of List.update!, List.update_try and List.update_try!: a list of
# one item, zero-sized items, unique and shared seamless slices, an index past
# the end, and an error the caller recovers from with the original list.

text : U64 -> Str
text = |i| "string ${i.to_str()} padded out to stay on the heap"

texts : U64 -> List(Str)
texts = |n| {
	var $out = List.with_capacity(n)
	for i in (0.U64).until(n) {
		$out = $out.append(text(i))
	}
	$out
}

show : Try(List(Str), [OutOfBounds, Rejected(Str)]) -> Str
show = |result| match result {
	Ok(list) => Str.join_with(list, ", ")
	Err(OutOfBounds) => "OutOfBounds"
	Err(Rejected(s)) => "Rejected ${s}"
}

# Polymorphic callers, so an open item type reaches each method.
change : List(a), U64, (a -> Try(a, [OutOfBounds, Rejected(Str)])) -> Try(List(a), [OutOfBounds, Rejected(Str)])
change = |list, index, f| list.update_try(index, f)

main! = |args| {
	n = if List.len(args) > 100 {
		0
	} else {
		5
	}
	edit = |s| Ok("${s} [edited]")
	reject = |s| Err(Rejected(s))

	# One item: closing the vacated slot leaves an empty list to release.
	echo!("one ok: ${show(texts(n - 4).update_try(0, edit))}\n")
	echo!("one err: ${show(texts(n - 4).update_try(0, reject))}\n")
	echo!("one err!: ${show(texts(n - 4).update_try!(0, reject))}\n")
	echo!("empty: ${show(texts(n - 5).update_try(0, edit))}\n")

	# Zero-sized items.
	units = List.repeat({}, n)
	unit_ok = units.update_try(2, |u| Ok(u)) ?? []
	unit_err = List.repeat({}, n).update_try(
		2,
		|_| if n == 5 {
			Err(Stop)
		} else {
			Ok({})
		},
	)
	unit_effect = List.repeat({}, n).update!(4, |u| u) ?? []
	echo!("units: ${unit_ok.len().to_str()} ${Str.inspect(unit_err)} ${unit_effect.len().to_str()}\n")

	# A slice that is the only reference to its allocation.
	echo!("slice ok: ${show((texts(n).drop_first(3).swap(0, 0) ?? []).update_try(1, edit))}\n")
	echo!("slice err: ${show((texts(n).drop_first(3).swap(0, 0) ?? []).update_try(0, reject))}\n")
	echo!("slice err!: ${show((texts(n).drop_first(3).swap(0, 0) ?? []).update_try!(1, reject))}\n")
	echo!("slice update!: ${show(widen((texts(n).drop_first(3).swap(0, 0) ?? []).update!(1, |s| "${s} [edited]")))}\n")

	# A slice of an allocation that stays live.
	whole = texts(n)
	echo!("shared slice: ${show(whole.drop_first(3).update_try(0, edit))} / ${show(whole.drop_first(3).update_try(0, reject))} / ${whole.len().to_str()} ${whole.get(3) ?? ""}\n")

	# The original list is intact after a failed update.
	original = texts(2)
	kept = original.update_try(1, reject) ?? original
	echo!("kept: ${Str.join_with(kept, ", ")}\n")

	echo!("polymorphic: ${show(change(texts(n - 3), 0, edit))} / ${show(change(texts(n - 3), 1, reject))}\n")

	# Allocations after the failures reuse any memory released too early.
	fresh = texts(50)
	echo!("fresh: ${fresh.len().to_str()} ${fresh.get(49) ?? ""}\n")
	Ok({})
}

widen : Try(List(Str), [OutOfBounds]) -> Try(List(Str), [OutOfBounds, Rejected(Str)])
widen = |result| match result {
	Ok(list) => Ok(list)
	Err(OutOfBounds) => Err(OutOfBounds)
}

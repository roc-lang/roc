# repro for https://github.com/roc-lang/roc/issues/13594
# List.update!, List.update_try and List.update_try! give the right items and
# release every heap string exactly once, whether the outer list is unique or
# shared, and whether the callback returns Ok or Err.
app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout

heap_str : Str, U64 -> Str
heap_str = |seed, n| "${n.to_str()} ${seed}: a string long enough to live on the heap"

rows : Str -> List(List(Str))
rows = |seed| {
	var $out = List.with_capacity(3)
	var $i = 0
	while $i < 3 {
		$out = $out.append([heap_str(seed, $i * 2), heap_str(seed, $i * 2 + 1)])
		$i = $i + 1
	}
	$out
}

short : List(List(Str)) -> Str
short = |outer| {
	short_row = |row| Str.join_with(row.map(|s| s.split_first(" ").map_ok(|pair| pair.before).ok_or("?")), ",")
	Str.join_with(outer.map(short_row), "|")
}

show : Try(List(List(Str)), [OutOfBounds, Rejected(U64)]) -> Str
show = |result| match result {
	Ok(outer) => short(outer)
	Err(OutOfBounds) => "OutOfBounds"
	Err(Rejected(len)) => "Rejected ${len.to_str()}"
}

show_update : Try(List(List(Str)), [OutOfBounds]) -> Str
show_update = |result| match result {
	Ok(outer) => short(outer)
	Err(OutOfBounds) => "OutOfBounds"
}

accept : List(Str), Str -> Try(List(Str), [OutOfBounds, Rejected(U64)])
accept = |row, extra| Ok(row.append(extra))

reject : List(Str), Str -> Try(List(Str), [OutOfBounds, Rejected(U64)])
reject = |row, extra| Err(Rejected(row.append(extra).len()))

main! = |args| {
	seed = args.first().ok_or("seed")
	extra = heap_str(seed, 9)

	# The first, middle and last item, then one past the end.
	var $i = 0
	while $i < 4 {
		index = $i
		at = index.to_str()

		Stdout.line!("unique ${at}: ${show(rows(seed).update_try(index, |row| accept(row, extra)))} / ${show(rows(seed).update_try(index, |row| reject(row, extra)))}")

		shared = rows(seed)
		shared_ok = shared.update_try(index, |row| accept(row, extra))
		shared_err = shared.update_try(index, |row| reject(row, extra))
		Stdout.line!("shared ${at}: ${show(shared_ok)} / ${show(shared_err)} / ${short(shared)}")

		effectful_ok = rows(seed).update_try!(
			index,
			|row| {
				Stdout.line!("accepting ${at}")
				accept(row, extra)
			},
		)
		effectful_err = rows(seed).update_try!(
			index,
			|row| {
				Stdout.line!("rejecting ${at}")
				reject(row, extra)
			},
		)
		Stdout.line!("unique! ${at}: ${show(effectful_ok)} / ${show(effectful_err)}")

		effectful_shared = rows(seed)
		effectful_shared_ok = effectful_shared.update_try!(index, |row| accept(row, extra))
		effectful_shared_err = effectful_shared.update_try!(index, |row| reject(row, extra))
		Stdout.line!("shared! ${at}: ${show(effectful_shared_ok)} / ${show(effectful_shared_err)} / ${short(effectful_shared)}")

		updated = rows(seed).update!(
			index,
			|row| {
				Stdout.line!("updating ${at}")
				row.append(extra)
			},
		)
		update_shared = rows(seed)
		updated_shared = update_shared.update!(index, |row| row.append(extra))
		Stdout.line!("update! ${at}: ${show_update(updated)} / ${show_update(updated_shared)} / ${short(update_shared)}")

		$i = $i + 1
	}
	Ok({})
}

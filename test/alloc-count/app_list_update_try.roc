app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# repro for https://github.com/roc-lang/roc/issues/13594
#
# List.update!, List.update_try and List.update_try! move the selected item out
# of a uniquely owned list while the callback runs, like List.update. Updating
# an inner list of a unique List(List(U64)) in place allocates nothing, and an
# Err from the callback is returned to the caller.
build_grid : U64, U64, U64 -> List(List(U64))
build_grid = |rows, cols, filled| {
	var $grid = List.with_capacity(rows)
	var $r = 0
	while $r < rows {
		var $row = List.with_capacity(cols)
		var $c = 0
		while $c < filled {
			$row = $row.append(0)
			$c = $c + 1
		}
		$grid = $grid.append($row)
		$r = $r + 1
	}
	$grid
}

fill_try : List(List(U64)), U64, U64 -> Try(List(List(U64)), [OutOfBounds])
fill_try = |grid, rows, count| {
	var $grid = grid
	var $i = 0
	while $i < count {
		n = $i
		$grid = $grid.update_try(n % rows, |row| row.set(n // rows, n))?
		$i = $i + 1
	}
	Ok($grid)
}

fill_try! : List(List(U64)), U64, U64 => Try(List(List(U64)), [OutOfBounds])
fill_try! = |grid, rows, count| {
	var $grid = grid
	var $i = 0
	while $i < count {
		n = $i
		$grid = $grid.update_try!(
			n % rows,
			|row| {
				_ = Host.alloc_count!()
				row.set(n // rows, n)
			},
		)?
		$i = $i + 1
	}
	Ok($grid)
}

fill! : List(List(U64)), U64, U64 => Try(List(List(U64)), [OutOfBounds])
fill! = |grid, rows, count| {
	var $grid = grid
	var $i = 0
	while $i < count {
		n = $i
		$grid = $grid.update!(
			n % rows,
			|row| {
				_ = Host.alloc_count!()
				row.append(n)
			},
		)?
		$i = $i + 1
	}
	Ok($grid)
}

total : Try(List(List(U64)), [OutOfBounds]) -> U64
total = |result| match result {
	Ok(grid) => List.sum(grid.map(|row| List.sum(row)))
	Err(OutOfBounds) => 0
}

run! : Str => Str
run! = |input| {
	# Derived from the runtime input so compile-time evaluation cannot remove
	# the work being measured.
	rows = Str.count_utf8_bytes(input) - 8
	cols = 127
	count = rows * cols

	try_grid = build_grid(rows, cols, cols)
	try_before = Host.alloc_count!()
	try_filled = fill_try(try_grid, rows, count)
	try_allocs = Host.alloc_count!() - try_before

	effectful_try_grid = build_grid(rows, cols, cols)
	effectful_try_before = Host.alloc_count!()
	effectful_try_filled = fill_try!(effectful_try_grid, rows, count)
	effectful_try_allocs = Host.alloc_count!() - effectful_try_before

	# Each row starts empty, with room for every item appended to it.
	effectful_grid = build_grid(rows, cols, 0)
	effectful_before = Host.alloc_count!()
	effectful_filled = fill!(effectful_grid, rows, count)
	effectful_allocs = Host.alloc_count!() - effectful_before

	# The callback's own Err reaches the caller.
	inner_err = fill_try(build_grid(rows, cols, cols), rows, count + 1)

	"items: ${count.to_str()}; update_try: ${try_allocs.to_str()} allocations, sum ${total(try_filled).to_str()}; update_try!: ${effectful_try_allocs.to_str()} allocations, sum ${total(effectful_try_filled).to_str()}; update!: ${effectful_allocs.to_str()} allocations, sum ${total(effectful_filled).to_str()}; inner error: ${Str.inspect(inner_err)};"
}

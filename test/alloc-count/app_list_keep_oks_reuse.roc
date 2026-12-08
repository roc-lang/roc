app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# When the `before` and `after` items share a layout, List.keep_oks and
# List.keep_errs reuse a uniquely owned input list in place, so they allocate
# nothing where list operations reuse allocations (--opt=size and --opt=speed).
numbers : U64 -> List(U64)
numbers = |offset| {
	var $list = List.with_capacity(8)
	var $i = 0
	while $i < 8 {
		$list = List.append($list, offset + $i)
		$i = $i + 1
	}
	$list
}

run! : Str => Str
run! = |input| {
	offset = Str.count_utf8_bytes(input)

	oks = numbers(offset)
	oks_before = Host.alloc_count!()
	oks_kept = List.keep_oks(
		oks,
		|n| if (n - offset) % 3 == 0 {
			Err({})
		} else {
			Ok(n * 2)
		},
	)
	oks_allocs = Host.alloc_count!() - oks_before
	expect oks_kept == [(offset + 1) * 2, (offset + 2) * 2, (offset + 4) * 2, (offset + 5) * 2, (offset + 7) * 2]

	errs = numbers(offset)
	errs_before = Host.alloc_count!()
	errs_kept = List.keep_errs(
		errs,
		|n| if (n - offset) % 3 == 0 {
			Err(n + 1)
		} else {
			Ok({})
		},
	)
	errs_allocs = Host.alloc_count!() - errs_before
	expect errs_kept == [offset + 1, offset + 4, offset + 7]

	"keep_oks/keep_errs reuse allocations: keep_oks ${oks_allocs.to_str()}, keep_errs ${errs_allocs.to_str()}\nkept lengths: ${List.len(oks_kept).to_str()} ${List.len(errs_kept).to_str()}"
}

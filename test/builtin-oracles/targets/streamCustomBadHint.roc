app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz

## `Stream.collect!` pre-sizes from `Ok(n)` and uses the unchecked
## `list_append_unsafe` while that reservation lasts. `Stream.custom` takes the
## hint from the caller, so this target passes hints that under- and
## over-count the real items and checks `collect!` still returns exactly the
## produced items without crashing or corrupting memory (roc-lang/roc#11695).
## An undercount used to crash with "Integer subtraction overflowed" from the
## `Ok(l - 1)` countdown; it now degrades to `Err(Unknown)`.
Case : { items : List(Str), hint : U8 }

case_gen : Fuzz.Generator(Case)
case_gen = Fuzz.map2(Fuzz.list(Fuzz.str, 80), Fuzz.u8, |items, hint| { items, hint })

test! : Case => Fuzz.Outcome
test! = |{ items, hint }| {
	stream = Stream.custom(
		0,
		Ok(hint.to_u64()),
		|index| match items.get(index) {
			Ok(value) => Ok((value, index + 1))
			Err(_) => Err(NoMore)
		},
	)
	collected = Stream.collect!(stream)
	if collected != items {
		crash "collect! with Ok(${hint.to_str()}) over ${items.len().to_str()} items did not return the source"
	}
	Fuzz.keep
}

target = Fuzz.target_with!({
	examples: [],
	name: "streamCustomBadHint",
	generator: case_gen,
	test!,
	show: Str.inspect,
})

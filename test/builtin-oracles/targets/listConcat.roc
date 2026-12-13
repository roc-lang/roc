app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Arbitrary

## Allocation invariant: `List.concat` allocates at most once (a single
## backing buffer sized for the combined length).
main! : List(U8) => U8
main! = |data| {
	first = Arbitrary.new(data)
	{ value: bytes1, state: second } = first.arbitrary_list_u8()
	{ value: bytes2, state: choices } = second.arbitrary_list_u8()
	{ value: retain1, state: last_choice } = choices.ratio(1, 2)
	{ value: retain2, .. } = last_choice.ratio(1, 2)
	tmp1 = if (retain1) bytes1 else []
	tmp2 = if (retain2) bytes2 else []

	out = Star.expect_allocs_at_most!(
		1,
		|| List.concat(bytes1, bytes2),
	)
	if List.len(out) != List.len(bytes1) + List.len(bytes2) {
		crash "concatenated list has the wrong length"
	}

	x = match List.first(tmp1) {
		Ok(value) => value
		Err(_) => 0
	}
	y = match List.first(tmp2) {
		Ok(value) => value
		Err(_) => 0
	}
	x.plus_wrap(y)
}

target = Fuzz.target_with!({
	examples: [],
	name: "listConcat",
	generator: Fuzz.raw_bytes,
	test!: |input| {
		_ = main!(input)
		Fuzz.keep
	},
	show: Str.inspect,
})

app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz

## Laziness and `map` over `Stream.custom` (roc-lang/roc#11695).
## Building a stream, reading its size hint, and wrapping it in `map`
## layers must never run `advance!` (the probe source crashes if it does).
## Driving a mapped list-backed source for `pulls` steps must yield the
## transformed items in source order, one source index per pull, and stopping
## early must not disturb anything.
Case : { items : List(Str), layers : U8, pulls : U8, known : Bool }

case_gen : Fuzz.Generator(Case)
case_gen = |state0| {
	{ value: items, state: s1 } = Fuzz.list(Fuzz.str, 40)(state0)
	{ value: layers, state: s2 } = Fuzz.u8_in(0, 3)(s1)
	{ value: pulls, state: s3 } = Fuzz.u8(s2)
	{ value: flag, state: s4 } = Fuzz.u8(s3)
	{ value: { items, layers, pulls, known: flag % 2 == 0 }, state: s4 }
}

wrap : Stream(Str), U8, Bool -> Stream(Str)
wrap = |stream, layers, effectful|
	if layers == 0 {
		stream
	} else if effectful {
		wrap(Stream.map(stream, |s| "${s}!"), layers - 1, !effectful)
	} else {
		wrap(Stream.map(stream, |s| "${s}?"), layers - 1, !effectful)
	}

suffix : U8, Bool -> Str
suffix = |layers, effectful|
	if layers == 0 {
		""
	} else if effectful {
		"!${suffix(layers - 1, !effectful)}"
	} else {
		"?${suffix(layers - 1, !effectful)}"
	}

test! : Case => Fuzz.Outcome
test! = |{ items, layers, pulls, known }| {
	probe_hint = if (known) Ok(items.len()) else Err(Unknown)
	probe : Stream(Str)
	probe = Stream.custom({}, probe_hint, |_| crash "advance! ran before the stream was pulled")
	if Stream.len_if_known(probe) != probe_hint {
		crash "len_if_known changed the probe hint"
	}
	_ = wrap(probe, layers, known)
	_ = Stream.map(probe, |s| "${s}#")

	hint = if (known) Ok(items.len()) else Err(Unknown)
	indexed = Stream.custom(
		0,
		hint,
		|index| match items.get(index) {
			Ok(value) => Ok(("${index.to_str()}:${value}", index + 1))
			Err(_) => Err(NoMore)
		},
	)
	mapped = wrap(indexed, layers, known)
	if Stream.len_if_known(mapped) != hint {
		crash "map changed the size hint"
	}
	tail = suffix(layers, known)
	limit = pulls.to_u64()
	var $rest = mapped
	var $pulled = 0
	var $done = Bool.False
	while !$done and $pulled < limit {
		match Stream.next!($rest) {
			One({ item, rest }) => {
				expected = match items.get($pulled) {
					Ok(value) => "${$pulled.to_str()}:${value}${tail}"
					Err(_) => {
						crash "mapped stream produced more items than the source"
					}
				}
				if item != expected {
					crash "pull ${$pulled.to_str()} produced the wrong mapped item"
				}
				$pulled = $pulled + 1
				$rest = rest
			}
			Skip(_) => {
				crash "mapped Stream.custom produced a Skip"
			}
			Done => {
				$done = Bool.True
			}
		}
	}
	if $done and $pulled != items.len() {
		crash "mapped stream ended after ${$pulled.to_str()} of ${items.len().to_str()} items"
	}
	Fuzz.keep
}

target = Fuzz.target_with!({
	examples: [],
	name: "streamCustomLazyMap",
	generator: case_gen,
	test!,
	show: Str.inspect,
})

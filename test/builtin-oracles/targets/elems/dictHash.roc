app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import DictModel
import OraclePolicy

## `Dict.to_hash`, `Dict.parser_for` and `Dict.encoder_for` over the three
## `DictModel` storage shapes.
##
## `Hasher` is opaque, so the hash is observed through a probe key whose
## equality always holds: a one-element `Set` of probes contains another
## probe exactly when the bucket lookup finds it, which requires equal
## hashes and fails with high probability otherwise. Each comparison is
## repeated under 64 salts written before the dictionary, and the verdict
## counts agreements. Equal dictionaries (any insertion order, capacity or
## removal history) must agree under every salt. Dictionaries that differ in
## one value, one key or one entry must agree under fewer than a quarter.
##
## The derived codec is observed through roc-star itself: every named
## example is encoded with `encoder_for` and decoded with `parser_for` before
## the property sees it. The input carries the raw entries next to each
## shaped dictionary, so the decoded dictionaries are compared with an
## independent description. `Fuzz.encode` must also be a function of the
## entries in order.
Mode : [Real, KeysOnly, Ordered]

Probe(k, v) := { salt : U64, mode : Mode, dict : Dict(k, v) }.{
	is_eq : Probe(k, v), Probe(k, v) -> Bool
	is_eq = |_, _| Bool.True

	## `KeysOnly` and `Ordered` are realistic defects: a hash of the keys
	## alone, and a hash of the entries in iteration order.
	to_hash : Probe(k, v), Hasher -> Hasher
		where [k.to_hash : k, Hasher -> Hasher, v.to_hash : v, Hasher -> Hasher]
	to_hash = |probe, hasher| {
		salted = Hasher.write_u64(hasher, probe.salt)
		match probe.mode {
			Real => Dict.to_hash(probe.dict, salted)
			KeysOnly => probe.dict.keys().to_hash(salted)
			Ordered => probe.dict.to_list().to_hash(salted)
		}
	}
}

salts : List(U64)
salts = List.from_iter((0.U64).until(64).iter())

## Under how many salts the two dictionaries' hashes agree.
agreements : Dict(k, v), Dict(k, v), Mode -> U64
	where [k.to_hash : k, Hasher -> Hasher, v.to_hash : v, Hasher -> Hasher]
agreements = |a, b, mode|
	salts.fold(
		0,
		|count, salt| {
			probe = Probe.{ salt, mode, dict: a }
			other = Probe.{ salt, mode, dict: b }
			if (Set.single(probe).contains(other)) count + 1 else count
		},
	)

Verdict : [Consistent, Split, Colliding]

## Equal dictionaries must agree everywhere; different ones mostly differ.
judge : Bool, U64 -> Verdict
judge = |equal, count|
	if equal {
		if (count == 64) Consistent else Split
	} else if count < 16 {
		Consistent
	} else {
		Colliding
	}

Input : { pairs : List((U8, U8)), order : List(U8), bytes : Dict(U8, U8), heap : Dict(Str, List(Str)), nested : Dict(Str, Dict(Str, List(Str))) }

## Shape the raw entries through the same functions the probes use, so a
## decoded dictionary is compared with an independent description.
shaped : DictModel.Shape(k, v), List((U8, U8)) -> Dict(k, v)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
shaped = |shape, pairs| DictModel.build(shape, DictModel.from_pairs(pairs), 0)

check! : DictModel.Shape(k, v), Dict(k, v), Input => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool, v.to_hash : v, Hasher -> Hasher, k.Fuzz.Encodable, v.Fuzz.Encodable]
check! = |shape, decoded, input| {
	model = DictModel.from_pairs(input.pairs)
	n = model.len()
	if DictModel.observe(shape, decoded) != model {
		crash "Dict.parser_for (${shape.name}) decoded ${Str.inspect(DictModel.observe(shape, decoded))}, expected ${Str.inspect(model)}"
	}
	built = shaped(shape, input.pairs)
	encoded_built = Star.measure!("encode built", || Fuzz.encode(built))
	encoded_decoded = Star.measure!("encode decoded", || Fuzz.encode(decoded))
	encoded_len = encoded_built.value.len()
	if OraclePolicy.lss_violated(encoded_built.stats.allocs + encoded_built.stats.reallocs > 40 or encoded_built.stats.requested_bytes > 4 * encoded_len + 512) {
		crash "Dict.encoder_for (${shape.name}) exceeded its budget: ${Str.inspect(encoded_built.stats)}"
	}
	if encoded_built.value != encoded_decoded.value {
		crash "Dict.encoder_for (${shape.name}) encoded equal dictionaries in the same order differently"
	}
	# Equal content with a different history: reverse insertion order,
	# extra capacity, and an entry inserted and removed again.
	permuted = input.order.fold(model, |m, k| if (DictModel.present(m, k % 32)) DictModel.insert(DictModel.remove(m, k % 32), k % 32, DictModel.find(m, k % 32) ?? 0) else m)
	reversed = DictModel.build(shape, DictModel.rev(permuted), 40)
	churned = DictModel.build(shape, model, 0).insert((shape.key)(40), (shape.value)(1)).remove((shape.key)(40))
	for (other, history) in [(reversed, "reordered"), (churned, "churned")] {
		if judge(Bool.True, agreements(decoded, other, Real)) != Consistent {
			crash "Dict.to_hash (${shape.name}) depends on ${history} history"
		}
	}
	if n > 1 and DictModel.rev(permuted) != model {
		if judge(Bool.True, agreements(decoded, reversed, Ordered)) != Split {
			crash "an order-dependent hash went undetected"
		}
		Star.mark!("mutant:order-dependent hash")
	}
	match model.first() {
		Ok((k, v)) => {
			stale = DictModel.build(shape, DictModel.insert(model, k, v.plus_wrap(1)), 0)
			moved = DictModel.build(shape, DictModel.remove(model, k).append((40, v)), 0)
			fewer = DictModel.build(shape, DictModel.remove(model, k), 0)
			for (other, change) in [(stale, "value"), (moved, "key"), (fewer, "entry")] {
				if judge(Bool.False, agreements(decoded, other, Real)) != Consistent {
					crash "Dict.to_hash (${shape.name}) ignored a changed ${change}"
				}
			}
			if judge(Bool.False, agreements(decoded, stale, KeysOnly)) != Colliding {
				crash "a hash that ignores values went undetected"
			}
			Star.mark!("mutant:hash ignores values")
			if Fuzz.encode(stale) == Fuzz.encode(decoded) {
				crash "Dict.encoder_for (${shape.name}) encoded a changed value identically"
			}
			lost = DictModel.observe(shape, fewer)
			if lost == model {
				crash "a decoder that drops an entry went undetected"
			}
			Star.mark!("mutant:dropped entry")
			Star.mark!("nonempty")
		}
		Err(_) => Star.mark!("empty")
	}
	if n >= 16 {
		Star.mark!("large")
	}
	Star.mark!(shape.name)
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if (
		input.pairs.len() > 32
		or input.order.len() > 32
		or input.pairs.any(|(k, _)| k >= 32)
		or input.bytes != shaped(DictModel.bytes, input.pairs)
		or input.heap != shaped(DictModel.heap, input.pairs)
		or input.nested != shaped(DictModel.nested, input.pairs)
	) {
		return Fuzz.reject
	}
	before = Star.live_alloc_count!()
	check!(DictModel.bytes, input.bytes, input)
	check!(DictModel.heap, input.heap, input)
	check!(DictModel.nested, input.nested, input)
	if Star.live_alloc_count!() != before {
		crash "the hash checks left the live count above its baseline"
	}
	Fuzz.keep
}

make : List((U8, U8)), List(U8) -> Input
make = |pairs, order| {
	pairs,
	order,
	bytes: shaped(DictModel.bytes, pairs),
	heap: shaped(DictModel.heap, pairs),
	nested: shaped(DictModel.nested, pairs),
}

generator : Fuzz.Generator(Input)
generator = Fuzz.map2(
	Fuzz.list(Fuzz.map2(Fuzz.u8_in(0, 31), Fuzz.u8, |k, v| (k, v)), 32),
	Fuzz.list(Fuzz.u8, 32),
	make,
)

## The 24 highest keys. roc-star decodes an example under a budget of 128
## containers, and an `Input` of `n` distinct keys from `p` pairs holds
## `6 + p + 3n` (the record, the pair list and each pair, the order list,
## the three dictionaries, each heap value's list and each nested value's
## dictionary and list), so every key at once would be rejected.
high_keys : List((U8, U8))
high_keys = List.from_iter((8.U8).until(32).iter()).map(|k| (k, k))

cases : List((Str, List((U8, U8)), List(U8)))
cases = [
	("empty", [], []),
	("single", [(0, 0)], [0]),
	("duplicate keys", [(1, 1), (2, 2), (1, 3)], [2, 1]),
	("same values", [(1, 7), (2, 7), (3, 7)], [3]),
	("value boundaries", [(31, 255), (0, 0), (16, 128)], [16, 31, 0]),
	("large table", high_keys, [9, 31, 8, 20]),
]

property = Fuzz.target_with!({
	examples: cases.map(|(name, pairs, order)| Fuzz.example({ name, revision: "1", make: || make(pairs, order) })),
	name: "elemsDictHash",
	generator,
	test!,
	show: |input| Str.inspect({ pairs: input.pairs, order: input.order }),
}).with_goals(["bytes", "heap", "nested", "empty", "nonempty", "large", "mutant:order-dependent hash", "mutant:hash ignores values", "mutant:dropped entry"])

target = Star.suite([
	property,
	Bench.workload({
		name: "hash a table",
		cases: [128, 256, 512, 1024, 2048, 4096, 8192],
		setup: |n| List.from_iter((0.U64).until(n).iter()).fold(Dict.with_capacity(n), |d, i| d.insert("key-${i.to_str()}-padded-beyond-small", [i])),
		run: |d| Set.single(d).contains(d),
		max_growth: Linear,
	}),
])

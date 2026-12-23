app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import DictProbe
import pf.Bench

## Persistence checker for `Dict.insert` with *refcounted* keys and values.
##
## `dictInsertAlias.roc` covers the same aliasing invariant
## with `U16`/`U8` payloads, where a wrongly shared in-place write can only
## show up as content drift. Refcounted payloads add failure modes that
## primitive ones cannot express at all:
##
##   * The `Found` branch of `Dict.insert` overwrites an entry with
##     `list_set_unsafe`, which must decref the element it replaces. With
##     primitive payloads that decref is a no-op and the path is never
##     exercised; with a heap `Str`/`List` it is real refcount arithmetic.
##   * If that decref runs against a *shared* entries list, a retained alias's
##     string is freed underneath it -- a use-after-free or double-free rather
##     than merely a wrong value. This target therefore *reads* the bytes of
##     every aliased key and value, so a freed payload is actually dereferenced
##     instead of sitting unread.
##   * The opposite slip, an over-incref, leaks. Contents stay correct, so only
##     libFuzzer's RSS ceiling catches it -- which is why this target churns
##     the same keys repeatedly rather than only growing.
##
## Keys are padded past `SMALL_STRING_SIZE` (24 bytes) so they are genuinely
## heap allocated; a short key would be stored inline and silently reduce this
## back to the primitive case. Values are non-empty `List(U8)`s for the same
## reason. Besides byte lists, the values are heap strings, lists of heap
## strings and nested dictionaries of lists, so a wrong decref can also free
## a payload two levels down.
Step : [
	Put(U16, U8),
	Overwrite(U16, U8),
	Drop(U16),
	Snapshot,
	DropOldestAlias,
]

## Deliberately small so the same keys are hit again and again, driving the
## `Found`/overwrite path where the replaced value must be decref'd.
key_space : U64
key_space = 24

key_gen : Fuzz.Generator(U16)
key_gen = Fuzz.map(Fuzz.u64_in(0, key_space - 1), |n| U64.to_u16_wrap(n))

## Padded well past the 24-byte small-string boundary so the key is heap
## allocated and therefore refcounted.
make_key : U16 -> Str
make_key = |n| "roc-star-dict-refcount-key-${U16.to_str(n)}"

## A non-empty byte list whose length varies with its raw value, every byte
## holding that value so it decodes from the first byte.
make_value : U8 -> List(U8)
make_value = |size| {
	count = U8.to_u64(size) % 7 + 1
	var $out = []
	var $i = 0
	while $i < count {
		$out = List.concat($out, [size])
		$i = $i + 1
	}
	$out
}

## Byte-list values as before, plus string, string-list and nested
## dictionary values from `DictProbe`, all under the same heap keys.
bytelists : DictProbe.Shape(Str, List(U8))
bytelists = {
	name: "byte lists",
	key: make_key,
	value: make_value,
	key_raw: |s| U16.from_str(s.drop_prefix("roc-star-dict-refcount-key-")) ?? crash "a key lost its shape",
	value_raw: |v| match v.first() {
		Ok(size) if v.len() == size.to_u64() % 7 + 1 and v.all(|b| b == size) => size
		_ => crash "a byte list lost its shape"
	},
}

with_keys : DictProbe.Shape(Str, v) -> DictProbe.Shape(Str, v)
with_keys = |shape| { ..shape, key: make_key, key_raw: bytelists.key_raw }

step_gen : Fuzz.Generator(Step)
step_gen = |state0| {
	{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 9)
	match kind {
		8 => { value: Snapshot, state: state1 }
		9 => { value: DropOldestAlias, state: state1 }
		6 => {
			{ value: k, state: s1 } = key_gen(state1)
			{ value: Drop(k), state: s1 }
		}
		# Weight overwrites heavily -- that is the refcount-sensitive path.
		4 | 5 | 7 => {
			{ value: k, state: s1 } = key_gen(state1)
			{ value: v, state: s2 } = Fuzz.u8(s1)
			{ value: Overwrite(k, v), state: s2 }
		}
		_ => {
			{ value: k, state: s1 } = key_gen(state1)
			{ value: v, state: s2 } = Fuzz.u8(s1)
			{ value: Put(k, v), state: s2 }
		}
	}
}

steps_gen : Fuzz.Generator(List(Step))
steps_gen = Fuzz.list(step_gen, 300)

Alias(v) : { dict : Dict(Str, v), expected : List((U16, U8)) }

## Force a real dereference of every aliased key and value. If a shared
## in-place write freed one of these, this is where it faults rather than
## silently comparing against released memory.
touch : DictProbe.Shape(Str, v), Str, v -> U64
touch = |shape, key, value|
	Str.count_utf8_bytes(key) + (shape.value_raw)(value).to_u64()

check_aliases : DictProbe.Shape(Str, v), List(Alias(v)) -> {}
	where [v.is_eq : v, v -> Bool]
check_aliases = |shape, aliases| {
	for alias in aliases {
		if Dict.len(alias.dict) != List.len(alias.expected) {
			crash "a retained Dict alias (${shape.name}) changed length after later inserts"
		}
		for (n, size) in alias.expected {
			k = (shape.key)(n)
			v = (shape.value)(size)
			match Dict.get(alias.dict, k) {
				Ok(live) => {
					if live != v {
						crash "a retained Dict alias (${shape.name}) returned a different value for a key"
					}
					# Dereference both payloads through the alias.
					if touch(shape, k, live) != touch(shape, k, v) {
						crash "a retained Dict alias's key/value bytes (${shape.name}) changed underneath it"
					}
				}
				Err(_) => crash "a retained Dict alias (${shape.name}) lost a key after later inserts"
			}
		}
	}
	{}
}

State(v) : { dict : Dict(Str, v), model : List((U16, U8)), aliases : List(Alias(v)) }

model_put : List((U16, U8)), U16, U8 -> List((U16, U8))
model_put = |model, key, value| {
	without = List.drop_if(model, |(k, _)| k == key)
	if List.len(without) == List.len(model) {
		List.concat(model, [(key, value)])
	} else {
		List.map(
			model,
			|(k, v)| if k == key {
				(k, value)
			} else {
				(k, v)
			},
		)
	}
}

apply! : DictProbe.Shape(Str, v), State(v), Step => State(v)
apply! = |shape, state, step|
	match step {
		Put(n, size) | Overwrite(n, size) => {
			key = (shape.key)(n)
			value = (shape.value)(size)
			{
				dict: DictProbe.written!("insert", Bool.True, state.dict, |d| Dict.insert(d, key, value)),
				model: model_put(state.model, n, size),
				aliases: state.aliases,
			}
		}
		Drop(n) => {
			key = (shape.key)(n)
			{
				dict: DictProbe.written!("remove", Bool.False, state.dict, |d| Dict.remove(d, key)),
				model: List.drop_if(state.model, |(k, _)| k == n),
				aliases: state.aliases,
			}
		}
		Snapshot => {
			kept = if List.len(state.aliases) >= 6 {
				List.drop_first(state.aliases, 1)
			} else {
				state.aliases
			}
			{
				dict: state.dict,
				model: state.model,
				aliases: List.concat(kept, [{ dict: state.dict, expected: state.model }]),
			}
		}
		DropOldestAlias => {
			dict: state.dict,
			model: state.model,
			aliases: if List.is_empty(state.aliases) {
				state.aliases
			} else {
				List.drop_first(state.aliases, 1)
			},
		}
	}

assert_live : DictProbe.Shape(Str, v), State(v) -> {}
	where [v.is_eq : v, v -> Bool]
assert_live = |shape, state| {
	if Dict.len(state.dict) != List.len(state.model) {
		crash "Dict.len (${shape.name}) disagreed with the reference model"
	}
	if Dict.len(state.dict) != List.len(Dict.to_list(state.dict)) {
		crash "Dict.to_list length (${shape.name}) disagreed with Dict.len"
	}
	for (n, size) in state.model {
		k = (shape.key)(n)
		v = (shape.value)(size)
		match Dict.get(state.dict, k) {
			Ok(live) => {
				if live != v {
					crash "Dict.get (${shape.name}) returned a different value than the reference model"
				}
				if touch(shape, k, live) != touch(shape, k, v) {
					crash "a live key/value's bytes (${shape.name}) did not survive"
				}
			}
			Err(_) => crash "Dict.get (${shape.name}) lost a key that the reference model still holds"
		}
	}
	{}
}

shaped : DictProbe.Shape(Str, v), List((U16, U8)) -> List((Str, v))
shaped = |shape, model| model.map(|(n, size)| ((shape.key)(n), (shape.value)(size)))

## A pre-sized unique overwrite must allocate nothing and free exactly the
## values it replaces. A retained snapshot must stay intact when the next
## insert changes the live value. The live count returns to its baseline
## once the statement's values drop.
check_alloc_invariants! : DictProbe.Shape(Str, v), U64 => {}
	where [v.is_eq : v, v -> Bool]
check_alloc_invariants! = |shape, count| {
	if count > 0 {
		raw = count.to_u8_wrap()
		owned = DictProbe.owned!(|| (shape.value)(raw))
		before = Star.live_alloc_count!()
		unique_overwrites!(shape, count, owned)
		DictProbe.settled!("unique overwrites", shape.name, before)
	} else {
		_ = Star.measure!("empty check", || Dict.insert(Dict.empty(), make_key(0), (shape.value)(0)))
		{}
	}
	{}
}

unique_overwrites! : DictProbe.Shape(Str, v), U64, U64 => {}
	where [v.is_eq : v, v -> Bool]
unique_overwrites! = |shape, count, owned| {
	var $triples = []
	var $ci = 0
	while $ci < count {
		n = U64.to_u16_wrap($ci)
		$triples = List.concat($triples, [(make_key(n), 1.U8, (shape.value)(2))])
		$ci = $ci + 1
	}

	var $ad = Dict.with_capacity(count)
	for (k, v1, _v2) in $triples {
		$ad = Dict.insert($ad, k, (shape.value)(v1))
	}

	measurement = Star.start_measure!("unique overwrites")
	for (k, _v1, v2) in $triples {
		$ad = Dict.insert($ad, k, v2)
	}
	stats = measurement.finish!()
	match DictProbe.released(stats, count * owned) {
		Exact => {}
		reason => crash "a pre-sized overwrite (${shape.name}) ${Str.inspect(reason)}: ${Str.inspect(stats)}"
	}
	# Alias the dict, then confirm the next overwrite copies instead of
	# mutating the shared backing store.
	match List.first($triples) {
		Ok((k, _v1, v2)) => {
			alias = $ad
			updated = (shape.value)(3)
			$ad = Dict.insert($ad, k, updated)
			if alias.get(k) != Ok(v2) or $ad.get(k) != Ok(updated) {
				crash "the overwrite (${shape.name}) corrupted a retained value"
			}
		}
		Err(_) => {}
	}
}

run! : DictProbe.Shape(Str, v), List(Step) => {}
	where [v.is_eq : v, v -> Bool]
run! = |shape, steps| {
	var $state = { dict: Dict.empty(), model: [], aliases: [] }
	for step in steps {
		next = apply!(shape, $state, step)
		check_aliases(shape, next.aliases)
		$state = next
	}
	final = $state

	assert_live(shape, final)
	check_aliases(shape, final.aliases)

	# Overwrite every live key while the retained aliases are still holding the
	# previous values, then re-verify them. This is the sharpest form of the
	# shared-backing decref: every write replaces a refcounted payload an alias
	# still points at.
	churned = List.fold(final.model, final.dict, |d, (n, size)| Dict.insert(d, (shape.key)(n), (shape.value)(size.plus_wrap(1))))
	extended = final.model.map(|(n, size)| (n, size.plus_wrap(1)))
	if DictProbe.inspect(churned, shaped(shape, extended)) != Valid {
		crash "overwriting existing keys (${shape.name}) lost a key or kept a stale value"
	}
	check_aliases(shape, final.aliases)
	if !final.model.is_empty() {
		if DictProbe.inspect(final.dict, shaped(shape, extended)) != Value {
			crash "ignored overwrites survived"
		}
		Star.mark!("mutant:ignored overwrite")
	}

	# Replay with removals that do nothing. The final comparison must notice
	# whenever no later write restores the removed key.
	var $kept = { dict: Dict.empty(), model: [], aliases: [] }
	for step in steps {
		previous = $kept.dict
		next = apply!(shape, $kept, step)
		$kept = match step {
			Drop(_) => { ..next, dict: previous }
			_ => next
		}
	}
	kept = $kept
	if DictProbe.inspect(kept.dict, shaped(shape, final.model)) != Valid {
		Star.mark!("mutant:ignored remove")
	}

	check_alloc_invariants!(shape, U64.min(24, steps.len()))
	DictProbe.check!(final.dict, shaped(shape, final.model), |v| (shape.value)((shape.value_raw)(v).plus_wrap(1)))
	if !final.aliases.is_empty() {
		Star.mark!("retained")
	}
	Star.mark!(shape.name)
}

test! : List(Step) => Fuzz.Outcome
test! = |steps| {
	if steps.len() > 300 {
		return Fuzz.reject
	}
	run!(bytelists, steps)
	run!(with_keys(DictProbe.strings), steps)
	run!(with_keys(DictProbe.lists), steps)
	run!(with_keys(DictProbe.nested), steps)
	DictProbe.check_growth!(steps.len())
	for step in steps {
		match step {
			Overwrite(_, _) => Star.mark!("replace")
			Drop(_) => Star.mark!("remove")
			DropOldestAlias => Star.mark!("release")
			_ => {}
		}
	}
	Fuzz.keep
}

cases : List((Str, List(Step)))
cases = [
	("empty", []),
	("overwrite", [Put(1, 2), Snapshot, Overwrite(1, 5), Snapshot, Drop(1), Put(1, 3), DropOldestAlias]),
	("churn", List.repeat(0.U8, 64).map_with_index(|_, i| Put((i % 24).to_u16_wrap(), i.to_u8_wrap()))),
	("drops", [Put(1, 2), Drop(1), Put(2, 3), Put(3, 4), Snapshot, Drop(2)]),
]

property = Fuzz.target_with!({
	examples: cases.map(|(name, values)| Fuzz.example({ name, revision: "1", make: || values })),
	name: "dictRefcountAlias",
	generator: steps_gen,
	test!,
	show: Str.inspect,
}).with_goals(DictProbe.goals.concat(["unique overwrites", "retained", "replace", "remove", "release", "byte lists", "strings", "lists", "nested", "mutant:ignored overwrite", "mutant:ignored remove", "mutant:rebuilt table", "mutant:grew with room"]))

target = Star.suite([
	property,
	Bench.workload({
		name: "insert into shared table",
		cases: DictProbe.sizes,
		setup: |n| List.repeat(0.U64, n).map_with_index(|_, i| (make_key(i.to_u16_wrap()), [i.to_u8_wrap()])).fold(Dict.empty(), |d, (k, v)| d.insert(k, v)),
		run: |table| (table, table.insert(make_key(0), [100])),
		max_growth: Linear,
	}),
])

app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import OraclePolicy
import StrKit

## The byte views of a string against the generator's own byte list:
## `Str.count_utf8_bytes`, `Str.to_utf8`, `Str.iter_utf8`,
## `Str.drop_first_bytes`, `Str.drop_last_bytes`, `Str.to_str` and
## `Str.len`, for every storage shape.
##
## Counting, iterating, `to_str`, `len` and valid cuts allocate nothing,
## and a cut is a slice that survives its source. A cut inside a scalar is
## `Err(BadUtf8)`; a count at or past the end gives `Ok("")`. `to_utf8`
## copies at most once, and writing to the list it returns never reaches
## the string or a live alias. `List.from_iter` over `iter_utf8` requests
## exactly one buffer because the iterator knows its length.
count : Str -> U64
count = |value| value.count_utf8_bytes()

to_utf8 : Str -> List(U8)
to_utf8 = |value| value.to_utf8()

iter_utf8 : Str -> Iter(U8)
iter_utf8 = |value| value.iter_utf8()

drop_first : Str, U64 -> Try(Str, [BadUtf8])
drop_first = |value, n| value.drop_first_bytes(n)

drop_last : Str, U64 -> Try(Str, [BadUtf8])
drop_last = |value, n| value.drop_last_bytes(n)

to_str : Str -> Str
to_str = |value| value.to_str()

len : Str -> [LearnAboutStringsInRoc(Str)]
len = |value| value.len()

Input : { text : List(U8), first : U8, last : U8, shape : U8 }

continuation : U8 -> Bool
continuation = |byte| byte >= 0x80 and byte < 0xC0

model_drop_first : List(U8), U64 -> Try(List(U8), [BadUtf8])
model_drop_first = |bytes, k|
	if k >= bytes.len() {
		Ok([])
	} else if continuation(bytes.get(k) ?? 0) {
		Err(BadUtf8)
	} else {
		Ok(bytes.drop_first(k))
	}

model_drop_last : List(U8), U64 -> Try(List(U8), [BadUtf8])
model_drop_last = |bytes, k|
	if k >= bytes.len() {
		Ok([])
	} else if continuation(bytes.get(bytes.len() - k) ?? 0) {
		Err(BadUtf8)
	} else {
		Ok(bytes.take_first(bytes.len() - k))
	}

scalars : List(U8) -> U64
scalars = |bytes| bytes.count_if(|b| !continuation(b))

## Read every byte through a fold, without building anything.
checksum : Iter(U8) -> U64
checksum = |iter| iter.fold(0, |acc, byte| acc.times_wrap(31).plus_wrap(byte.to_u64() + 1))

model_checksum : List(U8) -> U64
model_checksum = |bytes| bytes.fold(0, |acc, byte| acc.times_wrap(31).plus_wrap(byte.to_u64() + 1))

cut! : Str, (Str, U64 -> Try(Str, [BadUtf8])), List(U8), U64, StrKit.Kind, Try(List(U8), [BadUtf8]) => Try(Str, [BadUtf8])
cut! = |label, op, bytes, k, kind, expected| {
	{ value, held } = StrKit.shape(bytes, kind)
	{ value: result, stats } = Star.measure!(label, || op(value, k))
	got = result.map_ok(StrKit.bytes_of)
	if got != expected or !StrKit.holder_intact(held) {
		crash "${label}(${Str.inspect(bytes)}, ${k.to_str()}) of ${StrKit.kind_name(kind)} gave ${Str.inspect(got)}, expected ${Str.inspect(expected)}"
	}
	match result {
		Ok(part) => {
			grown = part.concat("!")
			if StrKit.bytes_of(grown) != StrKit.bytes_of(part).append('!') or !StrKit.holder_intact(held) {
				crash "${label}: growing the cut changed it or the source's parent"
			}
		}
		Err(BadUtf8) => {}
	}
	StrKit.check_budget(label, StrKit.none, stats)
	result
}

## The list `to_utf8` returns may share the string's storage. Writing to
## it must copy whenever the string or an alias can still see that storage.
check_to_utf8! : List(U8), StrKit.Kind => {}
check_to_utf8! = |bytes, kind| {
	{ value, held } = StrKit.shape(bytes, kind)
	n = bytes.len()
	{ value: list, stats } = Star.measure!("to_utf8", || to_utf8(value))
	if list != bytes {
		crash "to_utf8 of ${StrKit.kind_name(kind)} gave ${Str.inspect(list)}, expected ${Str.inspect(bytes)}"
	}
	StrKit.check_budget("to_utf8", if (n == 0) StrKit.none else { calls: 1, bytes: n + 8, live: 1 }, stats)
	written = list.set(0, 0xFF) ?? list
	appended = list.append(0)
	if !StrKit.holder_intact(held) or appended != bytes.append(0) or (n > 0 and written.get(0) != Ok(0xFF)) {
		crash "writing to the list from to_utf8 reached the string or its alias"
	}
	if n > 0 and !StrKit.unique(kind) {
		if StrKit.judge(bytes, list, held, written) != CorruptHolder {
			crash "a write through the shared list went undetected"
		}
		Star.mark!("mutant:list writes through")
	}
}

## `to_utf8` on a live string: the list write must not reach it.
check_live_list! : List(U8) => {}
check_live_list! = |bytes| {
	value = StrKit.fresh(bytes)
	list = to_utf8(value)
	written = list.set(0, 0xFF) ?? list
	if StrKit.bytes_of(value) != bytes or (bytes.len() > 0 and written.get(0) != Ok(0xFF)) {
		crash "writing to the list changed the live string"
	}
}

test! : Input => Fuzz.Outcome
test! = |input| {
	bytes = input.text
	if bytes.len() > 1024 or !StrKit.valid(bytes) {
		return Fuzz.reject
	}
	n = bytes.len()
	StrKit.boundary!(n)
	kind = StrKit.kind_of(input.shape)
	Star.mark!(StrKit.kind_name(kind))

	# Counting and iterating read the string without allocating.
	{ value, held } = StrKit.shape(bytes, kind)
	counted = Star.measure!("count_utf8_bytes", || count(value))
	summed = Star.measure!("iterate", || checksum(iter_utf8(value)))
	collected = Star.measure!("collect", || List.from_iter(iter_utf8(value)))
	same = Star.measure!("to_str", || to_str(value))
	guidance = Star.measure!("len", || len(value))
	if counted.value != n or summed.value != model_checksum(bytes) or collected.value != bytes {
		crash "count ${counted.value.to_str()} or iteration ${Str.inspect(collected.value)} disagrees with ${Str.inspect(bytes)}"
	}
	if StrKit.bytes_of(same.value) != bytes or !StrKit.holder_intact(held) {
		crash "to_str changed the string"
	}
	match guidance.value {
		LearnAboutStringsInRoc(text) => {
			if StrKit.first_index(text.to_utf8(), "Str.count_utf8_bytes".to_utf8()).is_err() {
				crash "len's guidance does not point to Str.count_utf8_bytes"
			}
		}
	}
	StrKit.check_budget("count_utf8_bytes", StrKit.none, counted.stats)
	StrKit.check_budget("iterate", StrKit.none, summed.stats)
	StrKit.check_budget("to_str", StrKit.none, same.stats)
	StrKit.check_budget("len", StrKit.none, guidance.stats)
	# A known length lets the collector request one exact buffer.
	StrKit.check_budget("collect", if (n == 0) StrKit.none else { calls: 1, bytes: n + 8, live: 1 }, collected.stats)

	# Direct `for`-loop stepping over `value.iter_utf8()` via `start_measure!` /
	# `finish!` avoids measurement closures and uses loop step slots even when
	# `OraclePolicy.boxy_closures` is True.
	var $direct_acc = 0.U64
	for_window = Star.start_measure!("for iter_utf8")
	for byte in value.iter_utf8() {
		$direct_acc = $direct_acc.times_wrap(31).plus_wrap(byte.to_u64() + 1)
	}
	for_stats = for_window.finish!()
	if $direct_acc != model_checksum(bytes) {
		crash "direct for iter_utf8 checksum disagreed with ${Str.inspect(bytes)}"
	}
	if for_stats.allocs + for_stats.reallocs + for_stats.deallocs != 0 or for_stats.requested_bytes != 0 or for_stats.exit_live_allocs != for_stats.entry_live_allocs {
		crash "direct for iter_utf8 allocated (boxy_closures=${Str.inspect(OraclePolicy.boxy_closures)}): ${Str.inspect(for_stats)}"
	}
	Star.mark!("direct for iter_utf8 zero-alloc")

	# `Str.inspect(value.iter_utf8().collect())` with concrete `List(U8)` type
	# (unannotated `#13705` is an intentional type error cleanly rejected by `roc build`).
	collected_method : List(U8)
	collected_method = value.iter_utf8().collect()
	inspected_bytes = Str.inspect(collected_method)
	if inspected_bytes != Str.inspect(bytes) {
		crash "Str.inspect(iter_utf8().collect()) gave ${inspected_bytes}, expected ${Str.inspect(bytes)}"
	}
	Star.mark!("inspect iter_utf8 collect")

	check_to_utf8!(bytes, kind)
	check_live_list!(bytes)

	k = input.first.to_u64() % (n + 3)
	j = input.last.to_u64() % (n + 3)
	expected_first = model_drop_first(bytes, k)
	expected_last = model_drop_last(bytes, j)
	head = cut!("drop_first_bytes", drop_first, bytes, k, kind, expected_first)
	tail = cut!("drop_last_bytes", drop_last, bytes, j, kind, expected_last)
	if head.map_ok(StrKit.bytes_of) != expected_first or tail.map_ok(StrKit.bytes_of) != expected_last {
		crash "a cut did not survive its source"
	}

	when_cut!(bytes, k, expected_first, Front)
	when_cut!(bytes, j, expected_last, Back)
	if scalars(bytes) != n {
		Star.mark!("multibyte")
		if decide(n, scalars(bytes)) != Wrong {
			crash "counting scalars went undetected"
		}
		Star.mark!("mutant:count scalars")
	}
	if n > 0 {
		if decide(model_checksum(bytes), model_checksum(bytes.drop_last(1))) != Wrong {
			crash "an iterator that skips the last byte went undetected"
		}
		Star.mark!("mutant:iterator skips last byte")
	}
	StrKit.resource_controls!(StrKit.none, n)
	Fuzz.keep
}

decide : U64, U64 -> [Right, Wrong]
decide = |expected, got| if (expected == got) Right else Wrong

when_cut! : List(U8), U64, Try(List(U8), [BadUtf8]), [Front, Back] => {}
when_cut! = |bytes, k, expected, side| {
	n = bytes.len()
	name = match side {
		Front => "first"
		Back => "last"
	}
	match expected {
		Err(BadUtf8) => {
			Star.mark!("cut inside scalar ${name}")
			# Cutting anyway leaves a string that starts or ends mid-scalar.
			wrong = match side {
				Front => bytes.drop_first(k)
				Back => bytes.take_first(n - k)
			}
			if Ok(wrong) == expected {
				crash "cutting inside a scalar went undetected"
			}
			Star.mark!("mutant:cut inside scalar")
		}
		Ok(rest) if k >= n => {
			Star.mark!(if (k == n) "cut at end ${name}" else "cut past end ${name}")
			if k > n and rest == [] {
				# An unchecked cut past the end would not be empty.
				Star.mark!("count past end")
			}
		}
		Ok(rest) if k == 0 => {
			Star.mark!("cut nothing ${name}")
			if rest != bytes {
				crash "a zero cut changed the string"
			}
		}
		Ok(rest) => {
			Star.mark!("cut at boundary ${name}")
			# Off by one: one byte fewer removed.
			wrong = match side {
				Front => bytes.drop_first(k - 1)
				Back => bytes.take_first(n - k + 1)
			}
			if Ok(wrong) == Ok(rest) {
				crash "an off-by-one cut went undetected"
			}
			Star.mark!("mutant:off by one cut")
		}
	}
}

ex : Str, List(U8), U8, U8, U8 -> Fuzz.Example(Input)
ex = |name, text, first, last, shape| Fuzz.example({ name, revision: "1", make: || { text, first, last, shape } })

property = Fuzz.target_with!({
	name: "strBytes",
	generator: { text: StrKit.text(48), first: Fuzz.u8, last: Fuzz.u8, shape: Fuzz.u8 }.Fuzz,
	examples: [
		ex("empty", [], 0, 0, 0),
		ex("empty past end", [], 2, 1, 1),
		ex("ascii boundary cuts", "Roc".to_utf8(), 1, 1, 0),
		ex("cut inside scalars", "鹏🐦".to_utf8(), 1, 1, 2),
		ex("cut at end", "சி".to_utf8(), 6, 6, 3),
		ex("cut past end", "abc".to_utf8(), 5, 4, 4),
		ex("cut nothing", "x".to_utf8(), 0, 0, 1),
		ex("inline limit", "abcdefghijklmnopqrstuvw".to_utf8(), 23, 22, 0),
		ex("heap boundary", "abcdefghijklmnopqrstuvwx".to_utf8(), 1, 23, 3),
		ex("heap slice cut", "a heap string with é inside it for slicing".to_utf8(), 21, 18, 2),
		ex("shared slice cut", "a heap string with é inside it for slicing".to_utf8(), 20, 19, 4),
		ex("spare heap", "spare storage".to_utf8(), 6, 7, 1),
		ex("shared heap list write", "a shared heap string to convert to bytes".to_utf8(), 0, 0, 3),
		ex("embedded NUL", [0, 'a', 0], 1, 1, 0),
		ex("surrounding space", " padded\n".to_utf8(), 1, 1, 3),
		ex("four-byte tail", "abc🦆".to_utf8(), 4, 2, 2),
	],
	test!,
	show: Str.inspect,
}).with_goals(
	StrKit.boundary_goals.concat(StrKit.shape_goals).concat([
		"multibyte",
		"cut inside scalar first",
		"cut inside scalar last",
		"cut at end first",
		"cut at end last",
		"cut past end first",
		"cut past end last",
		"count past end",
		"cut nothing first",
		"cut nothing last",
		"cut at boundary first",
		"cut at boundary last",
		"direct for iter_utf8 zero-alloc",
		"inspect iter_utf8 collect",
		"mutant:list writes through",
		"mutant:count scalars",
		"mutant:iterator skips last byte",
		"mutant:cut inside scalar",
		"mutant:off by one cut",
		"mutant:extra copy",
	]),
)

target = Star.suite([
	property,
	Bench.workload({ name: "iterate", cases: StrKit.sizes, setup: StrKit.sample, run: |s| checksum(iter_utf8(s)), max_growth: Linear }),
	Bench.workload({ name: "to_utf8 inline then heap", cases: [8.U64, 16, 23, 24, 64, 256, 1024, 4096, 16384], setup: StrKit.sample, run: to_utf8, max_growth: Linear }),
	Bench.workload({ name: "count", cases: StrKit.sizes, setup: StrKit.sample, run: count, max_growth: Constant }),
	Bench.workload({ name: "drop_first_bytes", cases: StrKit.sizes, setup: StrKit.sample, run: |s| drop_first(s, 10), max_growth: Constant }),
	Bench.workload({ name: "drop_last_bytes", cases: StrKit.sizes, setup: StrKit.sample, run: |s| drop_last(s, 10), max_growth: Constant }),
])

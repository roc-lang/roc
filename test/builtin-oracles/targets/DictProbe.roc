import pf.Fuzz
import pf.Star
import OraclePolicy

DictProbe :: {}.{

	## The list model has unique keys. Account for every entry even when
	## the bucket lookup path and the iteration path disagree.
	Verdict : [Valid, Count, Missing, Value]

	inspect : Dict(k, v), List((k, v)) -> Verdict
		where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
	inspect = |dict, model| {
		if dict.len() != model.len() {
			return Count
		}
		for (key, value) in model {
			match dict.get(key) {
				Err(_) => return Missing
				Ok(actual) if actual != value => return Value
				Ok(_) => {}
			}
		}
		Valid
	}

	check! : Dict(k, v), List((k, v)), (v -> v) => {}
		where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
	check! = |dict, model, damage| {
		if inspect(dict, model) != Valid {
			crash "incorrect final dictionary"
		}
		match model.first() {
			Err(_) => Star.mark!("empty")
			Ok((key, value)) => {
				if inspect(dict.remove(key), model) != Count {
					crash "dropped entry survived"
				}
				Star.mark!("mutant:lost entry")
				if inspect(dict.insert(key, damage(value)), model) != Value {
					crash "stale value survived"
				}
				Star.mark!("mutant:changed value")
				if inspect(dict, model) != Valid {
					crash "writes to copies changed the original"
				}
			}
		}
	}

	## Logically equal tables with different storage: plain numbers, heap
	## strings, heap lists of heap strings, and dictionaries of heap lists.
	## Every string is longer than the 23-byte small-string limit and encodes
	## its raw number in its length, so decoding never parses and every
	## payload is refcounted.
	Shape(k, v) : { name : Str, key : U16 -> k, value : U8 -> v, key_raw : k -> U16, value_raw : v -> U8 }

	text : Str, U64 -> Str
	text = |letter, raw| letter.repeat(24 + raw)

	untext : Str -> U64
	untext = |s| s.count_utf8_bytes() - 24

	numbers : Shape(U16, U8)
	numbers = { name: "numbers", key: |r| r, value: |r| r, key_raw: |r| r, value_raw: |r| r }

	strings : Shape(Str, Str)
	strings = {
		name: "strings",
		key: |r| text("k", r.to_u64()),
		value: |r| text("v", r.to_u64()),
		key_raw: |s| untext(s).to_u16_wrap(),
		value_raw: |s| untext(s).to_u8_wrap(),
	}

	lists : Shape(Str, List(Str))
	lists = {
		name: "lists",
		key: |r| text("k", r.to_u64()),
		value: |r| [text("v", r.to_u64()), text("w", r.to_u64())],
		key_raw: |s| untext(s).to_u16_wrap(),
		value_raw: |v| match v {
			[a, b] if untext(a) == untext(b) => untext(a).to_u8_wrap()
			_ => crash "a list value lost its shape"
		},
	}

	nested : Shape(Str, Dict(Str, List(Str)))
	nested = {
		name: "nested",
		key: |r| text("k", r.to_u64()),
		value: |r| Dict.single(text("n", r.to_u64()), [text("i", r.to_u64())]),
		key_raw: |s| untext(s).to_u16_wrap(),
		value_raw: |d| match d.to_list() {
			[(k, [i])] if untext(k) == untext(i) => untext(k).to_u8_wrap()
			_ => crash "a nested value lost its shape"
		},
	}

	## The live allocations one freshly built value owns. Build it from a
	## runtime number, so that nothing is folded into static storage.
	owned! : (() => a) => U64
	owned! = |make| {
		built = Star.measure!("owned", make)
		actual = built.stats.exit_live_allocs + OraclePolicy.when_boxy(1, 0)
		if (actual >= built.stats.entry_live_allocs) actual - built.stats.entry_live_allocs else 0
	}

	## Strip the single freed closure box from a `Star.measure!` result
	## under `.boxy` lowering so `released` checks exact ownership.
	unbox_stats : Star.Stats -> Star.Stats
	unbox_stats = |stats| {
		adjusted =
			if stats.entry_live_allocs > 0 and stats.deallocs > 0 {
				{ ..stats, entry_live_allocs: stats.entry_live_allocs - 1, deallocs: stats.deallocs - 1 }
			} else {
				stats
			}
		OraclePolicy.when_boxy(adjusted, stats)
	}

	## A statement whose values have all been dropped must leave the live
	## count where it found it: a leak stays above, a double release below.
	## The label and shape name are literals, and the message is built only
	## on failure, so the check itself holds no allocation while it counts.
	settled! : Str, Str, U64 => {}
	settled! = |label, name, before| {
		after = Star.live_alloc_count!()
		if after != before {
			crash "${label} (${name}) left ${after.to_str()} live allocations instead of ${before.to_str()}"
		}
	}

	## In-place writes over a uniquely owned table: no allocator traffic, and
	## the live count falls by exactly what the replaced entries owned.
	released : Star.Stats, U64 -> [Exact, Allocated, Leaked, OverReleased]
	released = |stats, freed|
		if OraclePolicy.lss_violated(!no_traffic(stats)) {
			Allocated
		} else if stats.exit_live_allocs + freed > stats.entry_live_allocs {
			Leaked
		} else if stats.exit_live_allocs + freed < stats.entry_live_allocs {
			OverReleased
		} else {
			Exact
		}

	## One insert or remove applied to a replayed table makes at most one
	## copy of the entry list and the bucket table. A write with room that
	## works in place (no allocator traffic) leaves the capacity unchanged,
	## and a remove always has room. A write that copies a shared table sizes
	## the copy's entry list from its contents, as `List` does, so its
	## capacity only has to cover the entries. The key and value are built
	## before the write. Replays run hundreds of writes, so the allocator
	## counters are read directly instead of opening a measured region per
	## write.
	written! : Str, Bool, Dict(k, v), (Dict(k, v) -> Dict(k, v)) => Dict(k, v)
	written! = |label, grows, dict, write| {
		before = dict.capacity()
		room = !grows or dict.len() < before
		start = Star.alloc_count!()
		out = write(dict)
		traffic = Star.alloc_count!() - start
		after = out.capacity()
		len = out.len()
		match write_cost(traffic, room, before, after, len) {
			Fits => {}
			Copied => OraclePolicy.check_lss!(|{}| crash "Dict.${label} on a replayed table Copied: capacity ${before.to_str()} -> ${after.to_str()}, ${traffic.to_str()} allocations")
			reason => crash "Dict.${label} on a replayed table ${Str.inspect(reason)}: capacity ${before.to_str()} -> ${after.to_str()}, ${traffic.to_str()} allocations"
		}
		if write_cost(traffic + 3, room, before, after, len) != Copied {
			crash "a rebuilt table went undetected"
		}
		Star.mark!("mutant:rebuilt table")
		if len > 0 {
			if write_cost(traffic + 3, room, before, len - 1, len) != Short {
				crash "a capacity below the length went undetected"
			}
		}
		if room and traffic == 0 {
			if write_cost(traffic, room, before, before + 1, len) != Grew {
				crash "a write that grew a table with room went undetected"
			}
			Star.mark!("mutant:grew with room")
		}
		out
	}

	## `Dict.clear` on a replayed table, whose sharing the replay does not
	## track. A unique table keeps its capacity and a shared one clears to a
	## capacity of 0, so the result is empty with one of those two
	## capacities, and neither case allocates.
	cleared! : Dict(k, v) => Dict(k, v)
	cleared! = |dict| {
		before = dict.capacity()
		start = Star.alloc_count!() + Star.requested_bytes!()
		out = Dict.clear(dict)
		traffic = Star.alloc_count!() + Star.requested_bytes!() - start
		after = out.capacity()
		if OraclePolicy.lss_violated(traffic != 0) or !out.is_empty() or (after != before and after != 0) {
			crash "Dict.clear on a replayed table: capacity ${before.to_str()} -> ${after.to_str()}, ${traffic.to_str()} allocations or bytes"
		}
		out
	}

	WriteCost : [Fits, Copied, Grew, Short]

	write_cost : U64, Bool, U64, U64, U64 -> WriteCost
	write_cost = |traffic, room, before, after, len|
		if after < len {
			Short
		} else if traffic > 2 {
			Copied
		} else if room and traffic == 0 and after != before {
			Grew
		} else {
			Fits
		}

	no_traffic : Star.Stats -> Bool
	no_traffic = |stats| stats.allocs == 0 and stats.reallocs == 0 and stats.requested_bytes == 0

	## Retaining every intermediate dictionary forces a full copy at each
	## insertion. One bulk allocation per table would be linear in n.
	check_growth! : U64 => {}
	check_growth! = |n| {
		if n == 64 {
			before = Star.live_alloc_count!()
			retained_versions!(n)
			settled!("retained versions", "numbers", before)
		}
	}

	retained_versions! : U64 => {}
	retained_versions! = |n| {
		if n == 64 {
			waste = Star.measure!(
				"retained versions",
				|| {
					var $versions = [Dict.with_capacity(n)]
					for i in (0.U64).until(n) {
						previous = $versions.last() ?? crash "missing dictionary"
						$versions = $versions.append(previous.insert(i, i))
					}
					$versions
				},
			)
			if waste.value.len() != n + 1 or no_traffic(waste.stats) or waste.stats.requested_bytes <= n * n {
				crash "retained versions failed to expose quadratic copies"
			}
			Star.mark!("mutant:quadratic copies")
		}
	}

	sizes : List(U64)
	sizes = [128, 256, 512, 1024, 2048, 4096, 8192]

	counts : List(Fuzz.Example(U64))
	counts = [0.U64, 1, 2, 7, 8, 15, 16, 31, 32, 63, 64, 65, 255, 512].map(|n|
		Fuzz.example({ name: "count-${n.to_str()}", revision: "1", make: || n }))

	goals : List(Str)
	goals = ["empty", "mutant:lost entry", "mutant:changed value", "mutant:quadratic copies"]
}

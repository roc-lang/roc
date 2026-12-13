import pf.Fuzz
import pf.Star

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

	no_traffic : Star.Stats -> Bool
	no_traffic = |stats| stats.allocs == 0 and stats.reallocs == 0 and stats.requested_bytes == 0

	## Retaining every intermediate dictionary forces a full copy at each
	## insertion. One bulk allocation per table would be linear in n.
	check_growth! : U64 => {}
	check_growth! = |n| {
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

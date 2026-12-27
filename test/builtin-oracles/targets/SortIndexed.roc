import pf.Star

SortIndexed :: {}.{
	# For a consistent comparator, a permutation in key order with
	# increasing positions within each tie is the unique stable sort.
	# Never ask an inconsistent comparator to attest to its own output.
	Order : [Before, Same, After, Unconstrained]
	Problem : [Valid, Length, Position, Damaged, Duplicated, Inversion, Tie]
	Model(a) : {
		length : U64,
		original : U64 -> a,
		position : a -> U64,
		reindex : a, U64 -> a,
		damage : a -> a,
		order : a, a -> Order,
	}

	inspect : Model(a), List(a) -> Problem where [a.is_eq : a, a -> Bool]
	inspect = |model, sorted| {
		if sorted.len() != model.length {
			return Length
		}
		var $seen = List.repeat(False, model.length)
		for item in sorted {
			index = (model.position)(item)
			if index >= model.length {
				return Position
			}
			if item != (model.original)(index) {
				return Damaged
			}
			if $seen.get(index) == Ok(True) {
				return Duplicated
			}
			$seen = $seen.set(index, True) ?? crash "missing seen bit"
		}
		var $i = 1.U64
		while $i < model.length {
			a = sorted.get($i - 1) ?? crash "missing predecessor"
			b = sorted.get($i) ?? crash "missing successor"
			match (model.order)(a, b) {
				After => return Inversion
				Same if (model.position)(a) > (model.position)(b) => return Tie
				_ => {}
			}
			$i = $i + 1
		}
		Valid
	}

	goals : List(Str)
	goals = ["mutant:lost item", "mutant:invented position", "mutant:duplicate", "mutant:damaged payload"]

	stable_goals : List(Str)
	stable_goals = goals.concat(["mutant:inversion", "mutant:unstable tie"])

	check! : Model(a), List(a) => {} where [a.is_eq : a, a -> Bool]
	check! = |model, sorted| {
		result = inspect(model, sorted)
		if result != Valid {
			crash "sort violated the indexed model: ${Str.inspect(result)}"
		}
		if model.length >= 2 {
			if inspect(model, sorted.drop_last(1)) != Length {
				crash "a missing item went undetected"
			}
			Star.mark!("mutant:lost item")
			first = sorted.get(0) ?? crash "missing first item"
			second = sorted.get(1) ?? crash "missing second item"
			invented = sorted.set(0, (model.reindex)(first, model.length)) ?? crash "cannot invent item"
			if inspect(model, invented) != Position {
				crash "an out-of-range position went undetected"
			}
			Star.mark!("mutant:invented position")
			duplicate = sorted.set(1, first) ?? crash "cannot duplicate item"
			if inspect(model, duplicate) != Duplicated {
				crash "a duplicated item went undetected"
			}
			Star.mark!("mutant:duplicate")
			broken = sorted.set(0, (model.damage)(first)) ?? crash "cannot damage item"
			if inspect(model, broken) != Damaged {
				crash "a damaged payload went undetected"
			}
			Star.mark!("mutant:damaged payload")
			swap = sorted.swap(0, 1) ?? crash "cannot swap pair"
			match (model.order)(first, second) {
				Same => {
					if inspect(model, swap) != Tie {
						crash "reversing a tie went undetected"
					}
					Star.mark!("mutant:unstable tie")
				}
				Before => {
					if inspect(model, swap) != Inversion {
						crash "an inverted pair went undetected"
					}
					Star.mark!("mutant:inversion")
				}
				After => crash "first pair out of order"
				Unconstrained => {
					if inspect(model, swap) != Valid {
						crash "the permutation check imposed an order"
					}
					Star.mark!("arbitrary permutation")
				}
			}
		}
	}
}

import pf.Star
import ListHoProbe

## Effectful callbacks for the listHo targets. A traced item carries its
## position, so the callback can mark a per-position event, and trace rules
## registered inside the measured region before the call fix how many times
## and in which order the callback saw each item.
HoEffect :: {}.{

	## An item made from its byte and position: the position times 256 plus
	## the byte. `key` recovers the byte and `position` the index.
	indexed : U8, U64 -> U64
	indexed = |k, i| i * 256 + k.to_u64()

	key : U64 -> U64
	key = |x| x % 256

	position : U64 -> U64
	position = |x| x // 256

	## One event name per position, built before any measured region.
	labels : Str, U64 -> List(Str)
	labels = |prefix, n| {
		var $out = List.with_capacity(n)
		var $i = 0
		while $i < n {
			$out = $out.append("${prefix} ${$i.to_str()}")
			$i = $i + 1
		}
		$out
	}

	label : List(Str), U64 -> Str
	label = |names, x| names.get(position(x)) ?? crash "no label for position ${position(x).to_str()}"

	## Positions 0 up to `visited` each occur once, in order; later
	## positions never occur.
	visits : List(Str), U64 -> List(Star.TraceRule)
	visits = |names, visited| {
		var $rules = []
		var $i = 0
		while $i < names.len() {
			name = names.get($i) ?? crash "visits index"
			if $i < visited {
				$rules = $rules.append(Count(name, 1))
				if $i + 1 < visited {
					$rules = $rules.append(Before(name, names.get($i + 1) ?? crash "visits next"))
				}
			} else {
				$rules = $rules.append(Forbidden(name))
			}
			$i = $i + 1
		}
		$rules
	}

	## The bytes of every event name the rules mention. Reading the rules'
	## contents after the live count keeps the list alive across it; a length
	## alone does not, as the compiler may read it early and release the list
	## inside the measured region.
	rule_bytes : List(Star.TraceRule) -> U64
	rule_bytes = |rules| rules.fold(
		0,
		|n, rule| match rule {
			Before(first, second) => n + first.count_utf8_bytes() + second.count_utf8_bytes()
			Count(event, _) => n + event.count_utf8_bytes()
			Forbidden(event) => n + event.count_utf8_bytes()
		},
	)

	label_bytes : List(Str) -> U64
	label_bytes = |names| names.fold(0, |n, name| n + name.count_utf8_bytes())

	Case(a, r) : {
		label : Str,
		keys : List(U8),
		shape : ListHoProbe.Shape,
		make : U8, U64 -> a,
		pad : a,
		heap : a -> U64,
		op! : List(a) => r,
		expected : r,
		storage : r -> U64,
		owned : U64,
		limit : U64,
		rules : List(Star.TraceRule),
		hold : List(Str),
	}

	## ListHoProbe.run! for an effectful call, with its trace rules. `hold`
	## lists the labels the callback captures, so they stay alive until after
	## the live count is read.
	run! : Case(a, r) => Star.Stats where [a.is_eq : a, a -> Bool, r.is_eq : r, r -> Bool]
	run! = |case| {
		expected_keep = ListHoProbe.snapshot(case.keys, case.make, case.pad, case.shape)
		rules = case.rules
		rule_size = rule_bytes(rules)
		hold_size = label_bytes(case.hold)
		base = Star.live_alloc_count!()
		storage = ListHoProbe.owner(case.keys, case.make, case.pad, case.shape)
		keep = ListHoProbe.alias(storage, case.shape)
		input = ListHoProbe.view(storage, case.shape)
		result = Star.measure!(
			case.label,
			|| {
				Star.trace_rules!(rules)
				(case.op!)(input)
			},
		)
		# Read before any check: the result and the alias are used below.
		now = Star.live_alloc_count!()
		# The rules and the callback's labels were built before `base`; reading
		# their contents after the read keeps them alive across it.
		what = || "${case.label} on a ${ListHoProbe.name(case.shape)} list of ${case.keys.len().to_str()} (${rules.len().to_str()} trace rules naming ${rule_bytes(rules).to_str()} bytes, ${case.hold.len().to_str()} labels of ${label_bytes(case.hold).to_str()} bytes)"
		# Reading the rules' and labels' contents here, on every path, keeps
		# them alive across the read above.
		if rule_bytes(rules) != rule_size or label_bytes(case.hold) != hold_size {
			crash "${what()}: the trace rules or labels changed"
		}
		if result.value != case.expected {
			crash "${what()}: wrong result"
		}
		least = ListHoProbe.kept(keep, case.heap) + (case.storage)(result.value) + case.owned
		if now != base + least {
			crash "${what()}: ${now.to_i64_wrap().minus_wrap(base.to_i64_wrap()).to_str()} allocations alive, expected ${least.to_str()}: ${Str.inspect(result.stats)}"
		}
		if keep != expected_keep {
			crash "${what()}: the retained alias changed"
		}
		ListHoProbe.calls!(what(), case.limit, result.stats)
		result.stats
	}
}

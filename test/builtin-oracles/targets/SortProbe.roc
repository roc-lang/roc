import pf.Fuzz
import pf.Star
import OraclePolicy

SortProbe :: {}.{
	# Straddle the insertion-sort and scratch-buffer thresholds in Builtin.roc,
	# and include lengths that are split several times. Repeated keys cross run
	# boundaries.
	lengths : List(U64)
	lengths = [0, 1, 2, 3, 4, 15, 16, 17, 31, 32, 33, 95, 96, 97, 131, 132, 133, 257]

	sizes : List(U64)
	sizes = [256, 512, 1024, 2048, 4096, 8192, 16384]

	sample : U64 -> List(U64)
	sample = |n| List.repeat(0.U64, n).map_with_index(|_, i|
		i.times_wrap(11400714819323198485).plus_wrap(n) % 101)

	examples : (U64 -> a) -> List(Fuzz.Example(a))
	examples = |make| lengths.map(|n|
		Fuzz.example({ name: "length-${n.to_str()}", revision: "1", make: || make(n) }))

	boundaries : List(Str)
	boundaries = ["empty", "singleton", "31 items", "32 items", "131 items", "132 items", "mutant:quadratic storage", "mutant:excess allocations"]

	boundary! : U64 => {}
	boundary! = |n| {
		match n {
			0 => Star.mark!("empty")
			1 => Star.mark!("singleton")
			31 => Star.mark!("31 items")
			32 => Star.mark!("32 items")
			131 => Star.mark!("131 items")
			132 => Star.mark!("132 items")
			_ => {}
		}
	}

	# Each scratch or copy buffer has a header of at most two words.
	# For index sorting only the indices need scratch. sort_by has one
	# (key, item) buffer and one output buffer in addition to scratch.
	Storage : [Direct(U64), Shared(U64), Indirect, Projected]
	Budget : { allocs : U64, bytes : U64 }

	budget : U64, Storage -> Budget
	budget = |n, storage| {
		scratch : U64
		scratch = if (n >= 32) 1 else 0
		copy : U64
		copy = if (n >= 2) 1 else 0
		match storage {
			Direct(width) => { allocs: scratch, bytes: scratch * (width * n + 16) }
			Shared(width) => { allocs: scratch + copy, bytes: (scratch + copy) * (width * n + 16) }
			Indirect => { allocs: scratch + copy, bytes: (scratch + copy) * (8 * n + 16) }
			Projected => { allocs: scratch + 2, bytes: (scratch + 1) * (24 * n + 16) + 16 * n + 16 }
		}
	}

	over : Budget, Star.Stats -> [Valid, TooManyBytes, TooManyCalls]
	over = |limit, stats| {
		if stats.requested_bytes > limit.bytes {
			TooManyBytes
		} else if stats.allocs + stats.reallocs > limit.allocs {
			TooManyCalls
		} else {
			Valid
		}
	}

	prefixes : U64, U64 -> List(List(U64))
	prefixes = |n, seed| {
		var $prefixes = List.with_capacity(n)
		for i in (0.U64).until(n) {
			$prefixes = $prefixes.append(List.repeat(seed + i, i + 1))
		}
		$prefixes
	}

	check_budget! : U64, Storage, Star.Stats => {}
	check_budget! = |n, storage, stats| {
		limit = budget(n, storage)
		if OraclePolicy.lss_violated(over(limit, stats) != Valid) {
			crash "sort of ${n.to_str()} exceeded ${Str.inspect(limit)} with ${Str.inspect(stats)}"
		}
		# Negative control for an accidental prefix copy on every iteration.
		# The result escapes the measured region so LLVM must retain the work.
		if n == 132 {
			waste = Star.measure!("quadratic control", || prefixes(n, stats.entry_live_bytes))
			if waste.value.len() != n or over(limit, waste.stats) != TooManyBytes {
				crash "a triangular scratch buffer survived the requested bytes check"
			}
			Star.mark!("mutant:quadratic storage")
			# Same fault at a small size. Its bytes fit the budget, but
			# six allocation requests exceed even the projected-key limit.
			calls = Star.measure!("call count control", || prefixes(5, stats.entry_live_bytes))
			if calls.value.len() != 5 or over(limit, calls.stats) != TooManyCalls {
				crash "excess allocation requests went undetected"
			}
			Star.mark!("mutant:excess allocations")
		}
	}
}

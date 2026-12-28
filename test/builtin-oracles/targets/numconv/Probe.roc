import pf.Star
import OraclePolicy

## Allocation limits shared by the conversion targets.
Probe :: {}.{
	Budget : { calls : U64, bytes : U64, live : U64 }

	## Scalar conversions allocate nothing and leave nothing alive.
	none : Budget
	none = { calls: 0, bytes: 0, live: 0 }

	over : Budget, Star.Stats -> [Valid, ExcessCalls, ExcessBytes, Leaked]
	over = |limit, stats|
		if stats.allocs + stats.reallocs > limit.calls {
			ExcessCalls
		} else if stats.requested_bytes > limit.bytes {
			ExcessBytes
		} else if stats.exit_live_allocs > stats.entry_live_allocs + limit.live {
			Leaked
		} else {
			Valid
		}

	## `live` counts the allocations the returned value may still own when
	## the region ends; anything beyond that is a leaked temporary.
	check! : Str, Budget, Star.Stats => {}
	check! = |label, limit, stats| {
		checked_stats = {
			..stats,
			allocs: OraclePolicy.measured_allocations(stats.allocs),
			reallocs: OraclePolicy.measured_allocations(stats.reallocs),
			requested_bytes: OraclePolicy.measured_allocations(stats.requested_bytes),
		}
		verdict = over(limit, checked_stats)
		if verdict != Valid {
			crash "${label}: ${Str.inspect(verdict)} against ${Str.inspect(limit)} with ${Str.inspect(stats)}"
		}
	}

	## The live count must be back at its baseline once the measured value
	## is gone.
	baseline! : Str, U64 => {}
	baseline! = |label, before| {
		after = Star.live_alloc_count!()
		if after != before {
			crash "${label}: the live allocation count moved from ${before.to_str()} to ${after.to_str()} across the measured statement"
		}
	}

	## Right after a measured statement the live count is its baseline plus
	## the allocations the result keeps: none for an inline result, one for
	## a heap string.
	settled! : Str, U64, U64 => {}
	settled! = |label, before, kept| {
		after = Star.live_alloc_count!()
		if after != before + kept {
			crash "${label}: the live allocation count moved from ${before.to_str()} to ${after.to_str()} across the measured statement, which keeps ${kept.to_str()}"
		}
	}

	## An allocation inside a region checked against `none` must be caught.
	## The seed keeps the list from becoming static data.
	control! : U64 => {}
	control! = |seed| {
		waste = Star.measure!("allocation control", || List.repeat(seed, 3))
		if waste.value.len() != 3 or over(none, waste.stats) == Valid {
			crash "an allocating conversion went undetected"
		}
		Star.mark!("mutant:allocating conversion")
	}
}

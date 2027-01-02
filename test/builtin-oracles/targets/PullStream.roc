import pf.Star
import OraclePolicy
import PullTrace

PullStream :: {}.{
	make : PullTrace.Case, Bool -> Stream(PullTrace.Item)
	make = |case, trace| Stream.custom(
		0,
		case.hint,
		|index| {
			if trace {
				Star.mark!("advance")
			}
			match case.items.get(index) {
				Ok(value) => Ok(({ index, value }, index + 1))
				Err(_) => Err(NoMore)
			}
		},
	)

	source : PullTrace.Case -> Stream(PullTrace.Item)
	source = |case| make(case, Bool.True)

	untraced : PullTrace.Case -> Stream(PullTrace.Item)
	untraced = |case| make(case, Bool.False)

	collect! : PullTrace.Case => List(PullTrace.Item)
	collect! = |case| {
		stream = source(case)
		n = case.items.len()
		collected = Star.measure!(
			"collect",
			|| {
				Star.count!("advance", n + 1)
				Stream.collect!(stream)
			},
		)
		PullTrace.check!(case, collected.value, collected.stats)
		collected.value
	}

	walk! : PullTrace.Case => {}
	walk! = |case| {
		var $rest = source(case)
		var $pulled = 0.U64
		while Bool.True {
			PullTrace.check_hint!(case.hint, $pulled, Stream.len_if_known($rest))
			stream = $rest
			step = Star.measure!(
				"step",
				|| {
					Star.count!("advance", 1)
					Stream.next!(stream)
				},
			)
			if OraclePolicy.lss_violated(step.stats.allocs + step.stats.reallocs > 4 or step.stats.requested_bytes > 512) {
				crash "Stream.next! step exceeded its budget: ${Str.inspect(step.stats)}"
			}
			match step.value {
				One({ item, rest }) => {
					PullTrace.check_item!(case.items, $pulled, item)
					$pulled = $pulled + 1
					$rest = rest
				}
				Skip(_) => crash "unexpected skip"
				Done => break
			}
		}
		if $pulled != case.items.len() {
			crash "stream ended early"
		}
		match Stream.next!($rest) {
			Done => Star.mark!("repeated Done")
			_ => crash "a finished stream produced another step"
		}
	}
}

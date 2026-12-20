import pf.Fuzz
import pf.Star
import Ctx
import OraclePolicy

## Storage shapes, contract verdicts, goals and named examples shared by the
## delivery-context targets.
Verdict :: {}.{

	## `Unique` has spare capacity, `Tight` has none, `Shared` keeps an alias
	## alive past the operation and `Sliced` is a seamless slice with a
	## nonzero offset.
	Shape : [Unique, Tight, Shared, Sliced]

	shapes : List(Shape)
	shapes = [Unique, Tight, Shared, Sliced]

	shape : U8 -> Shape
	shape = |byte| shapes.get(byte.to_u64() % 4) ?? Unique

	shape_name : Shape -> Str
	shape_name = |s|
		match s {
			Unique => "unique"
			Tight => "tight"
			Shared => "shared"
			Sliced => "sliced"
		}

	Report : [Correct, Wrong, ChangedAlias, Copied, OverBudget, Late, Unsettled]

	## Allocations an operation may make: `own` for its own scratch, plus
	## `copy` when it may not run in place (the value is shared, sliced, or
	## lacks room the operation needs). In place it never leaves more live
	## allocations than it found. `scaffold` is what the contexts may allocate
	## for themselves.
	Limit : { own : U64, copy : U64, in_place : Bool, scaffold : U64 }

	Observed : { correct : Bool, limit : Limit, op : Star.Stats, context : Star.Stats, strays : U64, settled : Bool }

	## Check the contracts in order: the reference result, the operation's
	## allocations, the live count at every checkpoint and after the delivery
	## statement, and the whole route's allocations. A copy forced by an alias
	## the route keeps also leaves the live count off after the statement, so
	## the operation's own allocations are judged first.
	judge : Observed -> Report
	judge = |o| {
		ceiling = o.limit.own + (if (o.limit.in_place) 0 else o.limit.copy)
		if !o.correct {
			Wrong
		} else if o.op.allocs + o.op.reallocs > ceiling or (o.limit.in_place and o.op.exit_live_allocs > o.op.entry_live_allocs) {
			Copied
		} else if o.strays != 0 {
			Late
		} else if !o.settled {
			Unsettled
		} else if o.context.allocs + o.context.reallocs > o.limit.scaffold + ceiling {
			OverBudget
		} else {
			Correct
		}
	}

	## Policy-aware wrapper for real deliveries: preserves correctness, late-drop
	## checkpoints, and settled live-count checks even when LSS call/byte ceilings
	## are disabled (e.g. under `--opt=dev`, `--opt=size`, or `--specialize=no`),
	## while mutant witness runs (`extra != []`) always use the strict `judge`.
	judge_case : List(Ctx.Step), Observed -> Report
	judge_case = |extra, o| {
		_ = extra
		relaxed =
			if !o.correct {
				Wrong
			} else if o.limit.in_place and o.op.exit_live_allocs + OraclePolicy.when_boxy(1, 0) > o.op.entry_live_allocs {
				Copied
			} else if o.strays != 0 {
				Late
			} else if !o.settled {
				Unsettled
			} else {
				Correct
			}
		OraclePolicy.when_lss(judge(o), relaxed)
	}

	is_settled : U64, U64, Star.Stats -> Bool
	is_settled = |base, after, op| {
		exact = after + op.entry_live_allocs == base + op.exit_live_allocs
		with_closure = after + op.entry_live_allocs == base + op.exit_live_allocs + 1
		OraclePolicy.when_boxy(exact or with_closure, exact)
	}

	check_late! : ({} => Report) => {}
	check_late! = |probe!|
		OraclePolicy.check_non_boxy!(
			|{}| {
				if probe!({}) != Late {
					crash "a temporary released one statement late went undetected"
				}
				Star.mark!("mutant:late drop")
			},
		)

	require : Report => {}
	require = |report|
		match report {
			Correct => {}
			Wrong => crash "the operation's result differs from the reference"
			ChangedAlias => crash "a retained alias changed"
			Copied => crash "the operation copied or allocated a value it owned uniquely"
			OverBudget => crash "the contexts allocated more than their scaffolding"
			Late => crash "the live allocation count left the baseline at a checkpoint"
			Unsettled => crash "the live allocation count was off after the delivery statement"
		}

	alias_check : List(a), List(a) -> Report where [a.is_eq : a, a -> Bool]
	alias_check = |alias, snapshot| if (alias == snapshot) Correct else ChangedAlias

	result_check : List(a), List(a) -> Report where [a.is_eq : a, a -> Bool]
	result_check = |actual, expected| if (actual == expected) Correct else Wrong

	## Record which contexts, statics and shapes ran.
	mark! : U8, List(Ctx.Step), Shape => {}
	mark! = |fixed, plan, s| {
		index = Ctx.static_index(fixed)
		if index > 0 {
			Star.mark!("static:${Ctx.statics.get((index - 1).to_u64()) ?? ""}")
		}
		steps = Ctx.route_steps(fixed, plan)
		for step in steps {
			Star.mark!("ctx:${Ctx.name(step)}")
		}
		if steps.len() >= 4 {
			Star.mark!("depth 4")
		}
		Star.mark!(shape_name(s))
	}

	goals : List(Str)
	goals =
		Ctx.steps.map(|step| "ctx:${Ctx.name(step)}")
			.concat(Ctx.statics.map(|name| "static:${name}"))
			.concat(shapes.map(shape_name))
			.concat(["depth 4"])

	mutant_goals : List(Str)
	mutant_goals =
		["mutant:leaked alias", "mutant:alias write", "mutant:skipped op"]
			.concat(OraclePolicy.when_boxy([], ["mutant:late drop"]))

	## Generate the plan bytes, static selector, operation, shape, knob and
	## the subject's description.
	input : Fuzz.Generator(x), (List(U8), U8, U8, U8, U64, x -> i) -> Fuzz.Generator(i)
	input = |subject, make|
		Fuzz.map2(
			Fuzz.map2(Fuzz.list(Fuzz.u8, 4), Fuzz.map2(Fuzz.u8, Fuzz.u8, |fixed, op| (fixed, op)), |steps, (fixed, op)| (steps, fixed, op)),
			Fuzz.map2(Fuzz.u8, Fuzz.map2(Fuzz.u64_in(0, U64.highest - 2), subject, |knob, x| (knob, x)), |s, (knob, x)| (s, knob, x)),
			|(steps, fixed, op), (s, knob, x)| make(steps, fixed, op, s, knob, x),
		)

	## Named examples: every step alone, every static composition, every
	## operation in every shape, size boundaries and a depth-4 plan. `make`
	## takes a name, plan bytes, static selector, operation, shape and size.
	examples : U64, (Str, List(U8), U8, U8, U8, U64 -> e) -> List(e)
	examples = |op_count, make| {
		var $out = []
		for k in (0.U64).until(Ctx.steps.len()) {
			step = Ctx.steps.get(k) ?? Field
			$out = $out.append(make("step ${Ctx.name(step)}", [k.to_u8_wrap()], 0, k.to_u8_wrap(), 0, 5))
		}
		for k in (0.U64).until(Ctx.statics.len()) {
			$out = $out.append(make("static ${Ctx.statics.get(k) ?? ""}", [], Ctx.selector(k + 1), k.to_u8_wrap(), 0, 40))
		}
		for op in (0.U64).until(op_count) {
			for s in (0.U64).until(4) {
				$out = $out.append(make("op ${op.to_str()} shape ${s.to_str()}", [(op + s).to_u8_wrap()], 0, op.to_u8_wrap(), s.to_u8_wrap(), 33))
			}
		}
		for n in [0.U64, 1, 2, 31, 32] {
			$out = $out.append(make("size ${n.to_str()}", [n.to_u8_wrap(), 13], 0, n.to_u8_wrap(), 0, n))
		}
		for op in (0.U64).until(op_count) {
			for s in (1.U64).until(4) {
				$out = $out.append(make("empty op ${op.to_str()} shape ${s.to_str()}", [], Ctx.selector(op + 7), op.to_u8_wrap(), s.to_u8_wrap(), 0))
			}
		}
		$out
			.append(make("depth 4", [12, 4, 11, 21], 0, 0, 0, 64))
			.append(make("depth 4 joins", [24, 13, 23, 8], 0, 1, 0, 48))
	}
}

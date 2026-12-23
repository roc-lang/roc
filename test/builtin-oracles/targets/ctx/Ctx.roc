import pf.Star
import CtxCross
import OraclePolicy

## Delivery contexts: small typed constructs that carry a value from its owner
## to an in-place builtin. Each context is a polymorphic function that passes
## its value through one construct (a dying record, a join, a closure, a box, a
## loop, ...) and hands the result to a continuation. A plan is a short list of
## steps; [`deliver!`](#Ctx.deliver) interprets it, so every composition is
## compiled once and chosen at run time, and targets also call the contexts
## directly in fixed nestings so each construct appears syntactically.
##
## Whether the value is still uniquely owned when it reaches the builtin is
## decided by ARC borrow inference, early drop placement, field takes from
## dying aggregates, consuming `Box.unbox`, `erased_capture_load`, join
## parameters, loop state, tail recursion and specialization (design.md "ARC
## Borrow Inference", "In-Place Mutation Interaction" and "Field Takes From
## Dying Aggregates"). None of the contexts keeps an alias of the value, so
## the value arrives with the ownership it had on entry.
##
## After every statement that leaves the value as the only allocation in
## flight, a context compares the live allocation count with the count taken
## before delivery started and adds the difference to a running tally of
## strays, so a temporary released one statement late is caught where it
## happens, not only at the end of the example.
Ctx :: {}.{

	Step : [Field, Nested, Update, Payload, Recursive, IfJoin, MatchJoin, Branch, TryJoin, Question, Once, Twice, Erased, Boxed, Loop, While, Fold, Recur, SpecState, Read, Listed, Dicted, Tuple, Probe, Peek, Within, BoxUpdate, Residual, EarlyReturn, Curried, ClosureRecord, TagClosure, ErasedTwice, MapOk, Guarded, Mutual, HigherOrder, Break, PairTag, ProbeCall, PeekCall, StrMatchJoin, CrossModule, Leak, Hold]

	## Every step the generator may choose. `Leak` and `Hold` are defects used
	## only by mutant witnesses.
	steps : List(Step)
	steps = [Field, Nested, Update, Payload, Recursive, IfJoin, MatchJoin, Branch, TryJoin, Question, Once, Twice, Erased, Boxed, Loop, While, Fold, Recur, SpecState, Read, Listed, Dicted, Tuple, Probe, Peek, Within, BoxUpdate, Residual, EarlyReturn, Curried, ClosureRecord, TagClosure, ErasedTwice, MapOk, Guarded, Mutual, HigherOrder, Break, PairTag, ProbeCall, PeekCall, StrMatchJoin, CrossModule]

	name : Step -> Str
	name = |step|
		match step {
			Field => "field"
			Nested => "nested"
			Update => "update"
			Payload => "payload"
			Recursive => "recursive"
			IfJoin => "if join"
			MatchJoin => "match join"
			Branch => "branch"
			TryJoin => "try join"
			Question => "question"
			Once => "once"
			Twice => "twice"
			Erased => "erased"
			Boxed => "boxed"
			Loop => "loop"
			While => "while"
			Fold => "fold"
			Recur => "recur"
			SpecState => "spec state"
			Read => "read"
			Listed => "listed"
			Dicted => "dicted"
			Tuple => "tuple"
			Probe => "probe"
			Peek => "peek"
			Within => "within"
			BoxUpdate => "box update"
			Residual => "residual"
			EarlyReturn => "early return"
			Curried => "curried"
			ClosureRecord => "closure record"
			TagClosure => "tag closure"
			ErasedTwice => "erased twice"
			MapOk => "map ok"
			Guarded => "guarded"
			Mutual => "mutual"
			HigherOrder => "higher order"
			Break => "break"
			PairTag => "pair tag"
			ProbeCall => "probe call"
			PeekCall => "peek call"
			StrMatchJoin => "str match join"
			CrossModule => "cross module"
			Leak => "leak"
			Hold => "hold"
		}

	## Decode fuzz bytes into a plan of at most four steps.
	plan : List(U8) -> List(Step)
	plan = |bytes|
		bytes.take_first(4).map(|byte| steps.get(byte.to_u64() % steps.len()) ?? Field)

	## Runtime data every context reads, so no construct folds away. `base`
	## is the live allocation count while only the delivered value (and any
	## alias the caller keeps) is alive.
	Env : { knob : U64, base : U64 }

	## The final operation's result and allocations, with the strays tallied
	## along the way.
	Out(s) : { value : s, op : Star.Stats, strays : U64 }

	## Boxy keeps the final operation and the current continuation boxed
	## across a checkpoint. Neither box belongs to the subject.
	settle! : Env, U64 => U64
	settle! = |env, strays| strays + distance(Star.live_alloc_count!(), env.base + OraclePolicy.when_boxy(2, 0))

	distance : U64, U64 -> U64
	distance = |a, b| if (a > b) a - b else b - a

	## Finish an operation measured as `op`: after it, the live count is the
	## baseline plus the allocations the operation itself left alive.
	finish! : Env, U64, { value : s, stats : Star.Stats } => Out(s)
	finish! = |env, strays, measured| {
		live = Star.live_alloc_count!()
		actual = live + measured.stats.entry_live_allocs
		# The operation consumed its own measurement closure.
		expected = env.base + measured.stats.exit_live_allocs + OraclePolicy.when_boxy(1, 0)
		{ value: measured.value, op: measured.stats, strays: strays + distance(actual, expected) }
	}

	## Allocations a context may make for its own scaffolding: one per box,
	## erased closure, list cell, recursive node and heap label, two for a
	## dictionary's entry and bucket lists. A copy of the delivered value is
	## never part of it, and since a copy made inside a context would leave
	## both the operation's measurement and the live count unchanged, this
	## ceiling is what catches one.
	scaffold : Step, U64 -> U64
	scaffold = |step, knob|
		match step {
			Recursive => depth(knob)
			Erased => 1
			Boxed => 1
			Listed => 1
			Dicted => 2
			Probe => 1
			BoxUpdate => 2
			Residual => 1
			MapOk => 0
			Guarded => 1
			ErasedTwice => 1
			PairTag => 1
			ProbeCall => 2
			StrMatchJoin => 1
			CrossModule => 1
			Hold => 1
			_ => 0
		}

	depth : U64 -> U64
	depth = |knob| 1 + knob % 4

	## Interpret `plan` from position `at`, then run `final!` on the value.
	deliver! : List(Step), U64, s, Env, U64, (s, Env, U64 => Out(s)) => Out(s)
		where [s.is_eq : s, s -> Bool]
	deliver! = |steps_, at, v, env, strays, final!| {
		match steps_.get(at) {
			Err(_) => final!(v, env, strays)
			Ok(step) => {
				next! = |x, st| deliver!(steps_, at + 1, x, env, st, final!)
				match step {
					Field => field!(v, env, strays, next!)
					Nested => nested!(v, env, strays, next!)
					Update => update!(v, env, strays, next!)
					Payload => payload!(v, env, strays, next!)
					Recursive => recursive!(v, env, strays, next!)
					IfJoin => if_join!(v, env, strays, next!)
					MatchJoin => match_join!(v, env, strays, next!)
					Branch => branch!(v, env, strays, next!)
					TryJoin => try_join!(v, env, strays, next!)
					Question => question!(v, env, strays, next!)
					Once => once!(v, env, strays, next!)
					Twice => twice!(v, env, strays, next!)
					Erased => erased!(v, env, strays, next!)
					Boxed => boxed!(v, env, strays, next!)
					Loop => loop!(v, env, strays, next!)
					While => while!(v, env, strays, next!)
					Fold => fold!(v, env, strays, next!)
					Recur => recur!(v, env, strays, next!)
					SpecState => spec_state!(v, env, strays, next!)
					Read => read!(v, env, strays, next!)
					Listed => listed!(v, env, strays, next!)
					Dicted => dicted!(v, env, strays, next!)
					Tuple => tuple!(v, env, strays, next!)
					Probe => probe!(v, env, strays, next!)
					Peek => peek!(v, env, strays, next!)
					Within => within!(v, env, strays, next!)
					BoxUpdate => box_update!(v, env, strays, next!)
					Residual => residual!(v, env, strays, next!)
					EarlyReturn => early_return!(v, env, strays, next!)
					Curried => curried!(v, env, strays, next!)
					ClosureRecord => closure_record!(v, env, strays, next!)
					TagClosure => tag_closure!(v, env, strays, next!)
					ErasedTwice => erased_twice!(v, env, strays, next!)
					MapOk => map_ok!(v, env, strays, next!)
					Guarded => guarded!(v, env, strays, next!)
					Mutual => mutual!(v, env, strays, next!)
					HigherOrder => higher_order!(v, env, strays, next!)
					Break => break!(v, env, strays, next!)
					PairTag => pair_tag!(v, env, strays, next!)
					ProbeCall => probe_call!(v, env, strays, next!)
					PeekCall => peek_call!(v, env, strays, next!)
					StrMatchJoin => str_match_join!(v, env, strays, next!)
					CrossModule => cross_module!(v, env, strays, next!)
					Leak => leak!(v, env, strays, next!)
					Hold => hold!(v, env, strays, next!)
				}
			}
		}
	}

	## Fixed nestings of contexts, written as direct calls so each construct
	## appears syntactically rather than only behind the dispatch in
	## [`deliver!`](#Ctx.deliver). [`static_index`](#Ctx.static_index) decodes the selector.
	statics : List(Str)
	statics = ["box field", "erased try", "twice loop", "recursive question", "dicted spec state", "listed while", "update once branch", "nested fold read", "payload recur tuple", "match boxed erased if", "peek field", "probe erased peek", "within residual", "closure record tag closure", "curried box update early return", "erased twice probe", "guarded map ok mutual", "pair tag break higher order", "peek call probe call", "str match cross guarded"]

	static_steps : U8 -> List(Step)
	static_steps = |fixed|
		match fixed {
			1 => [Boxed, Field]
			2 => [Erased, TryJoin]
			3 => [Twice, Loop]
			4 => [Recursive, Question]
			5 => [Dicted, SpecState]
			6 => [Listed, While]
			7 => [Update, Once, Branch]
			8 => [Nested, Fold, Read]
			9 => [Payload, Recur, Tuple]
			10 => [MatchJoin, Boxed, Erased, IfJoin]
			11 => [Peek, Field]
			12 => [Probe, Erased, Peek]
			13 => [Within, Residual]
			14 => [ClosureRecord, TagClosure]
			15 => [Curried, BoxUpdate, EarlyReturn]
			16 => [ErasedTwice, Probe]
			17 => [Guarded, MapOk, Mutual]
			18 => [PairTag, Break, HigherOrder]
			19 => [PeekCall, ProbeCall]
			20 => [StrMatchJoin, CrossModule, Guarded]
			_ => []
		}

	## The steps a route dispatches: the decoded plan followed by `extra`, or
	## only `extra` after a static composition.
	tail : U8, List(U8), List(Step) -> List(Step)
	tail = |fixed, bytes, extra| if (static_index(fixed) == 0) plan(bytes).concat(extra) else extra

	## Run the static composition `fixed` selects and then dispatch `steps_`,
	## or only dispatch `steps_` when `fixed` selects none.
	route! : U8, List(Step), s, Env, (s, Env, U64 => Out(s)) => Out(s)
		where [s.is_eq : s, s -> Bool]
	route! = |fixed, steps_, v, raw_env, final!| {
		env = { ..raw_env, knob: if (raw_env.knob >= U64.highest - 1) raw_env.knob % (U64.highest - 1) else raw_env.knob }
		k! = |x, st| deliver!(steps_, 0, x, env, st, final!)
		match static_index(fixed) {
			1 => boxed!(v, env, 0, |a, s1| field!(a, env, s1, k!))
			2 => erased!(v, env, 0, |a, s1| try_join!(a, env, s1, k!))
			3 => twice!(v, env, 0, |a, s1| loop!(a, env, s1, k!))
			4 => recursive!(v, env, 0, |a, s1| question!(a, env, s1, k!))
			5 => dicted!(v, env, 0, |a, s1| spec_state!(a, env, s1, k!))
			6 => listed!(v, env, 0, |a, s1| while!(a, env, s1, k!))
			7 => update!(v, env, 0, |a, s1| once!(a, env, s1, |b, s2| branch!(b, env, s2, k!)))
			8 => nested!(v, env, 0, |a, s1| fold!(a, env, s1, |b, s2| read!(b, env, s2, k!)))
			9 => payload!(v, env, 0, |a, s1| recur!(a, env, s1, |b, s2| tuple!(b, env, s2, k!)))
			10 => match_join!(v, env, 0, |a, s1| boxed!(a, env, s1, |b, s2| erased!(b, env, s2, |c, s3| if_join!(c, env, s3, k!))))
			11 => peek!(v, env, 0, |a, s1| field!(a, env, s1, k!))
			12 => probe!(v, env, 0, |a, s1| erased!(a, env, s1, |b, s2| peek!(b, env, s2, k!)))
			13 => within!(v, env, 0, |a, s1| residual!(a, env, s1, k!))
			14 => closure_record!(v, env, 0, |a, s1| tag_closure!(a, env, s1, k!))
			15 => curried!(v, env, 0, |a, s1| box_update!(a, env, s1, |b, s2| early_return!(b, env, s2, k!)))
			16 => erased_twice!(v, env, 0, |a, s1| probe!(a, env, s1, k!))
			17 => guarded!(v, env, 0, |a, s1| map_ok!(a, env, s1, |b, s2| mutual!(b, env, s2, k!)))
			18 => pair_tag!(v, env, 0, |a, s1| break!(a, env, s1, |b, s2| higher_order!(b, env, s2, k!)))
			19 => peek_call!(v, env, 0, |a, s1| probe_call!(a, env, s1, k!))
			20 => str_match_join!(v, env, 0, |a, s1| cross_module!(a, env, s1, |b, s2| guarded!(b, env, s2, k!)))
			_ => deliver!(steps_, 0, v, env, 0, final!)
		}
	}

	## A quarter of selector bytes (those that are 1 modulo 4) choose a static
	## composition, counted from 1 and wrapping; the rest dispatch the plan.
	## `selector` is the byte that chooses static composition `index`.
	static_index : U8 -> U8
	static_index = |fixed| if (fixed % 4 != 1) 0 else 1 + (fixed // 4) % 20

	selector : U64 -> U8
	selector = |index| (4 * (index - 1) + 1).to_u8_wrap()

	## The steps a route runs: the static composition's or the plan's.
	route_steps : U8, List(Step) -> List(Step)
	route_steps = |fixed, steps_| static_steps(static_index(fixed)).concat(steps_)

	## Scaffolding allowance of a whole route.
	scaffold_of : U8, List(Step), U64 -> U64
	scaffold_of = |fixed, steps_, knob| route_steps(fixed, steps_).fold(0, |sum, step| sum + scaffold(step, knob))

	## A field read from a record that dies at the read.
	field! : s, Env, U64, (s, U64 => r) => r
	field! = |v, env, strays, k!| {
		holder = { item: v, stamp: env.knob }
		x = holder.item
		k!(x, settle!(env, strays))
	}

	## A field of a record nested in another, taken by destructuring.
	nested! : s, Env, U64, (s, U64 => r) => r
	nested! = |v, env, strays, k!| {
		outer = { inner: { item: v, stamp: env.knob }, depth: 2.U64 }
		{ inner: { item, .. }, .. } = outer
		k!(item, settle!(env, strays))
	}

	## A record rebuilt by an update before its field is read.
	update! : s, Env, U64, (s, U64 => r) => r
	update! = |v, env, strays, k!| {
		first = { item: v, stamp: env.knob }
		second = { ..first, stamp: first.stamp + 1 }
		k!(second.item, settle!(env, strays))
	}

	## A tag payload matched out of a dying union.
	payload! : s, Env, U64, (s, U64 => r) => r
	payload! = |v, env, strays, k!| {
		wrapped = if (env.knob == U64.highest) Spare(env.knob) else Wrap(v)
		match wrapped {
			Wrap(x) => k!(x, settle!(env, strays))
			Spare(_) => crash "the knob never reaches U64.highest"
		}
	}

	## Wrap the value under several recursive nodes, built by a constructor
	## around a non-tail self call (a tail-recursion-modulo-cons candidate),
	## and unwrap it again by a self tail call.
	recursive! : s, Env, U64, (s, U64 => r) => r
	recursive! = |v, env, strays, k!| {
		x = unwrap(wrap_nodes(v, depth(env.knob)))
		k!(x, settle!(env, strays))
	}

	Nodes(s) := [Leaf(s), Node(Nodes(s))]

	wrap_nodes : s, U64 -> Nodes(s)
	wrap_nodes = |v, n| if (n == 0) Leaf(v) else Node(wrap_nodes(v, n - 1))

	unwrap : Nodes(s) -> s
	unwrap = |nodes|
		match nodes {
			Leaf(x) => x
			Node(inner) => unwrap(inner)
		}

	## An `if` whose branches compute the value differently and join.
	if_join! : s, Env, U64, (s, U64 => r) => r
	if_join! = |v, env, strays, k!| {
		x = if (env.knob % 2 == 0) v else pass(v, env.knob)
		k!(x, settle!(env, strays))
	}

	pass : s, U64 -> s
	pass = |v, _| v

	## A `match` with three arms producing the value.
	match_join! : s, Env, U64, (s, U64 => r) => r
	match_join! = |v, env, strays, k!| {
		x = match env.knob % 3 {
			0 => v
			1 => pass(v, 1)
			_ => { item: v }.item
		}
		k!(x, settle!(env, strays))
	}

	## The continuation runs inside each arm instead of after a join.
	branch! : s, Env, U64, (s, U64 => r) => r
	branch! = |v, env, strays, k!|
		if env.knob % 2 == 1 {
			k!(v, settle!(env, strays))
		} else {
			k!(pass(v, 0), settle!(env, strays))
		}

	lift : s, U64 -> Try(s, [Stop])
	lift = |v, knob| if (knob == U64.highest) Err(Stop) else Ok(v)

	## An `Ok` payload returned from a branching function and unwrapped by `??`.
	try_join! : s, Env, U64, (s, U64 => r) => r
	try_join! = |v, env, strays, k!| {
		x = lift(v, env.knob) ?? crash "lift never fails below U64.highest"
		k!(x, settle!(env, strays))
	}

	chain : s, U64 -> Try(s, [Stop])
	chain = |v, knob| {
		x = lift(v, knob)?
		y = lift(x, knob + 1)?
		Ok(y)
	}

	## Two `?` joins inside a helper whose result is matched.
	question! : s, Env, U64, (s, U64 => r) => r
	question! = |v, env, strays, k!| {
		match chain(v, env.knob % 1000) {
			Ok(x) => k!(x, settle!(env, strays))
			Err(Stop) => crash "chain never stops below U64.highest"
		}
	}

	## A closure capturing the value, called once and dropped.
	once! : s, Env, U64, (s, U64 => r) => r
	once! = |v, env, strays, k!| {
		give = |n| if (n == U64.highest) crash "unreachable knob" else v
		x = give(env.knob)
		k!(x, settle!(env, strays))
	}

	## A closure called twice: the first result is only read, the second call
	## is the closure's last use.
	twice! : s, Env, U64, (s, U64 => r) => r
		where [s.is_eq : s, s -> Bool]
	twice! = |v, env, strays, k!| {
		give = |n| if (n == U64.highest) crash "unreachable knob" else v
		peeked = give(env.knob)
		if peeked != peeked {
			crash "a value differs from itself"
		}
		x = give(env.knob + 1)
		k!(x, settle!(env, strays))
	}

	## A closure erased behind a box, unboxed and called once.
	erased! : s, Env, U64, (s, U64 => r) => r
	erased! = |v, env, strays, k!| {
		boxed = Box.box(|n| if (n == U64.highest) crash "unreachable knob" else v)
		give = Box.unbox(boxed)
		x = give(env.knob)
		k!(x, settle!(env, strays))
	}

	## A box that dies at its unbox.
	boxed! : s, Env, U64, (s, U64 => r) => r
	boxed! = |v, env, strays, k!| {
		boxed = Box.box(v)
		x = Box.unbox(boxed)
		k!(x, settle!(env, strays))
	}

	## Loop state carried through a `for` loop.
	loop! : s, Env, U64, (s, U64 => r) => r
	loop! = |v, env, strays, k!| {
		var $state = v
		for i in (0.U64).until(env.knob % 5) {
			$state = pass($state, i)
		}
		k!($state, settle!(env, strays))
	}

	## A record of loop state carried through a `while` loop.
	while! : s, Env, U64, (s, U64 => r) => r
	while! = |v, env, strays, k!| {
		var $state = { item: v, left: env.knob % 5 }
		while $state.left > 0 {
			$state = { item: $state.item, left: $state.left - 1 }
		}
		k!($state.item, settle!(env, strays))
	}

	## The value as the accumulator of a fold.
	fold! : s, Env, U64, (s, U64 => r) => r
	fold! = |v, env, strays, k!| {
		x = (0.U64).until(env.knob % 5).fold(v, |acc, i| pass(acc, i))
		k!(x, settle!(env, strays))
	}

	recur : s, U64 -> s
	recur = |acc, n| if (n == 0) acc else recur(pass(acc, n), n - 1)

	## The value as the accumulator of a self tail call.
	recur! : s, Env, U64, (s, U64 => r) => r
	recur! = |v, env, strays, k!| {
		x = recur(v, env.knob % 5)
		k!(x, settle!(env, strays))
	}

	spin : { item : s, left : U64 } -> s
	spin = |state| if (state.left == 0) state.item else spin({ item: state.item, left: state.left - 1 })

	## A record argument rebuilt by each self call, a call-pattern
	## specialization candidate.
	spec_state! : s, Env, U64, (s, U64 => r) => r
	spec_state! = |v, env, strays, k!| {
		x = spin({ item: v, left: env.knob % 5 })
		k!(x, settle!(env, strays))
	}

	## Borrowed reads that end before the mutation.
	read! : s, Env, U64, (s, U64 => r) => r
		where [s.is_eq : s, s -> Bool]
	read! = |v, env, strays, k!| {
		if v != v {
			crash "a value differs from itself"
		}
		k!(v, settle!(env, strays))
	}

	## The only item of a list literal, matched out of the dying list.
	listed! : s, Env, U64, (s, U64 => r) => r
	listed! = |v, env, strays, k!| {
		cell = [v]
		match cell {
			[x] => k!(x, settle!(env, strays))
			_ => crash "a one-item list has one item"
		}
	}

	## A value stored in a dictionary and read back while the dictionary dies.
	dicted! : s, Env, U64, (s, U64 => r) => r
	dicted! = |v, env, strays, k!| {
		table = Dict.single(env.knob, v)
		x = table.get(env.knob) ?? crash "the stored key is present"
		k!(x, settle!(env, strays))
	}

	## A tuple element taken by destructuring.
	tuple! : s, Env, U64, (s, U64 => r) => r
	tuple! = |v, env, strays, k!| {
		pair = (env.knob, v)
		(_, x) = pair
		k!(x, settle!(env, strays))
	}

	label : U64 -> Try(Str, [Stop])
	label = |knob| if (knob == U64.highest) Err(Stop) else Ok("probe-label-on-the-heap-".concat(knob.to_str()))

	## An owned heap string returned in `Ok` from a branching function,
	## consumed through the match's join and dropped there.
	probe! : s, Env, U64, (s, U64 => r) => r
	probe! = |v, env, strays, k!| {
		size = match label(env.knob) {
			Ok(text) => text.count_utf8_bytes()
			Err(Stop) => 0
		}
		settled = settle!(env, strays)
		if size < 24 {
			crash "the label is a heap string"
		}
		k!(v, settled)
	}

	## A second reference to the value returned in `Ok` from a branching
	## function, read in the match's join and dropped there, before the value
	## moves on.
	peek! : s, Env, U64, (s, U64 => r) => r
		where [s.is_eq : s, s -> Bool]
	peek! = |v, env, strays, k!| {
		same = match lift(v, env.knob) {
			Ok(seen) => seen == seen
			Err(Stop) => Bool.False
		}
		settled = settle!(env, strays)
		if !same {
			crash "a value differs from itself"
		}
		k!(v, settled)
	}

	## The continuation runs inside the body of an effectful closure that
	## captures the value and is called once.
	within! : s, Env, U64, (s, U64 => r) => r
	within! = |v, env, strays, k!| {
		act! = |n| if (n == U64.highest) crash "unreachable knob" else k!(v, settle!(env, strays))
		act!(env.knob)
	}

	## The value re-boxed from its own unboxed payload, the shape of a box
	## update, then unboxed.
	box_update! : s, Env, U64, (s, U64 => r) => r
	box_update! = |v, env, strays, k!| {
		first = Box.box(v)
		second = Box.box(pass(Box.unbox(first), env.knob))
		x = Box.unbox(second)
		k!(x, settle!(env, strays))
	}

	## A field taken from a dying record whose other refcounted field must
	## be released on its own.
	residual! : s, Env, U64, (s, U64 => r) => r
	residual! = |v, env, strays, k!| {
		holder = { item: v, other: "residual-field-on-the-heap-".concat(env.knob.to_str()) }
		size = holder.other.count_utf8_bytes()
		x = holder.item
		settled = settle!(env, strays)
		if size < 24 {
			crash "the other field is a heap string"
		}
		k!(x, settled)
	}

	## A value join one of whose branches returns early instead of reaching
	## the join.
	early_return! : s, Env, U64, (s, U64 => r) => r
	early_return! = |v, env, strays, k!| {
		x = if env.knob == U64.highest {
			return k!(v, strays)
		} else {
			pass(v, env.knob)
		}
		k!(x, settle!(env, strays))
	}

	## A closure returned by a closure, each capturing the value in turn.
	curried! : s, Env, U64, (s, U64 => r) => r
	curried! = |v, env, strays, k!| {
		make = |a| |b| if (a == b) crash "the knobs differ" else v
		give = make(env.knob)
		x = give(env.knob + 1)
		k!(x, settle!(env, strays))
	}

	## A closure read out of a dying record of closures and called.
	closure_record! : s, Env, U64, (s, U64 => r) => r
	closure_record! = |v, env, strays, k!| {
		table = { give: |n| if (n == U64.highest) crash "unreachable knob" else v, count: |n| n + 1 }
		x = (table.give)(env.knob)
		k!(x, settle!(env, strays))
	}

	## A closure carried as a tag payload, matched out and called.
	tag_closure! : s, Env, U64, (s, U64 => r) => r
	tag_closure! = |v, env, strays, k!| {
		carried = if (env.knob == U64.highest) Idle else Ready(|n| if (n == U64.highest) crash "unreachable knob" else v)
		match carried {
			Ready(give) => {
				x = give(env.knob)
				k!(x, settle!(env, strays))
			}
			Idle => crash "the knob never reaches U64.highest"
		}
	}

	## An erased closure called twice: the first result is only read.
	erased_twice! : s, Env, U64, (s, U64 => r) => r
		where [s.is_eq : s, s -> Bool]
	erased_twice! = |v, env, strays, k!| {
		boxed = Box.box(|n| if (n == U64.highest) crash "unreachable knob" else v)
		give = Box.unbox(boxed)
		peeked = give(env.knob)
		if peeked != peeked {
			crash "a value differs from itself"
		}
		x = give(env.knob + 1)
		k!(x, settle!(env, strays))
	}

	## An `Ok` payload transformed by the builtin `Try.map_ok` and unwrapped.
	map_ok! : s, Env, U64, (s, U64 => r) => r
	map_ok! = |v, env, strays, k!| {
		x = lift(v, env.knob).map_ok(|y| pass(y, env.knob)) ?? crash "lift never fails below U64.highest"
		k!(x, settle!(env, strays))
	}

	## A record matched by arms whose failing `if`-guard binds a heap value
	## (`aux`) alongside `item` before falling through to the remaining arms.
	guarded! : s, Env, U64, (s, U64 => r) => r
	guarded! = |v, env, strays, k!| {
		holder = {
			item: v,
			aux: Str.with_capacity(64).concat("guarded-heap-value-").concat(env.knob.to_str()).concat("-tail"),
			stamp: env.knob,
		}
		res = match holder {
			{ item, aux, stamp } if aux.count_utf8_bytes() == 0 or stamp == U64.highest =>
				if (aux.count_utf8_bytes() == U64.highest) crash "unreachable" else item
			{ item, aux, stamp } if stamp % 2 == 0 and aux.count_utf8_bytes() > 0 => item
			{ item, .. } => pass(item, 1)
		}
		k!(res, settle!(env, strays))
	}

	ping : s, U64 -> s
	ping = |v, n| if (n == 0) v else pong(v, n - 1)

	pong : s, U64 -> s
	pong = |v, n| if (n == 0) v else ping(v, n - 1)

	## The value carried through two mutually recursive functions.
	mutual! : s, Env, U64, (s, U64 => r) => r
	mutual! = |v, env, strays, k!| {
		x = ping(v, env.knob % 5)
		k!(x, settle!(env, strays))
	}

	apply_to : s, (s -> s) -> s
	apply_to = |v, f| f(v)

	## The value passed to a function argument by a higher-order helper.
	higher_order! : s, Env, U64, (s, U64 => r) => r
	higher_order! = |v, env, strays, k!| {
		x = apply_to(v, |y| pass(y, env.knob))
		k!(x, settle!(env, strays))
	}

	## Loop state carried through a loop that ends by `break`.
	break! : s, Env, U64, (s, U64 => r) => r
	break! = |v, env, strays, k!| {
		var $state = v
		var $i = 0
		while Bool.True {
			if $i >= env.knob % 5 {
				break
			}
			$state = pass($state, $i)
			$i = $i + 1
		}
		k!($state, settle!(env, strays))
	}

	## A payload taken from a two-payload tag whose other payload is a heap
	## string released on its own.
	pair_tag! : s, Env, U64, (s, U64 => r) => r
	pair_tag! = |v, env, strays, k!| {
		carried = if (env.knob == U64.highest) Lone(env.knob) else Pair(v, "pair-payload-on-the-heap-".concat(env.knob.to_str()))
		match carried {
			Pair(x, text) => {
				size = text.count_utf8_bytes()
				settled = settle!(env, strays)
				if size < 24 {
					crash "the other payload is a heap string"
				}
				k!(x, settled)
			}
			Lone(_) => crash "the knob never reaches U64.highest"
		}
	}

	text_size : Try(Str, [Stop]) -> U64
	text_size = |found|
		match found {
			Ok(text) => text.count_utf8_bytes()
			Err(Stop) => 0
		}

	## An owned heap string returned in `Ok` from a branching function and
	## passed straight to a borrowing helper. The helper has two call sites,
	## so it stays out of line and reads the `Ok` only through the call.
	probe_call! : s, Env, U64, (s, U64 => r) => r
	probe_call! = |v, env, strays, k!| {
		first = text_size(label(env.knob))
		after_first = settle!(env, strays)
		second = text_size(label(env.knob + 1))
		after_second = settle!(env, after_first)
		if first < 24 or second < 24 {
			crash "the labels are heap strings"
		}
		k!(v, after_second)
	}

	is_held : Try(s, [Stop]) -> Bool
	is_held = |found|
		match found {
			Ok(_) => Bool.True
			Err(Stop) => Bool.False
		}

	## Second references to the value returned in `Ok` from a branching
	## function and passed straight to a borrowing helper with two call
	## sites, before the value moves on. The helper's answers are checked
	## only after the continuation, so no branch separates the calls from
	## the mutation: each second reference must be released right after its
	## call for the value to arrive unshared.
	peek_call! : s, Env, U64, (s, U64 => r) => r
	peek_call! = |v, env, strays, k!| {
		first = is_held(lift(v, env.knob))
		second = is_held(lift(v, env.knob + 1))
		out = k!(v, settle!(env, strays))
		if !first or !second {
			crash "lift never fails below U64.highest"
		}
		out
	}

	## A heap `Str` matched on string literals and returned across a `str_match`
	## join edge (`#13512`) before being released.
	str_match_join! : s, Env, U64, (s, U64 => r) => r
	str_match_join! = |v, env, strays, k!| {
		tag = if (env.knob == U64.highest) "unreachable" else Str.with_capacity(48).concat("str-match-join-heap-prefix-").concat((env.knob % 4).to_str())
		joined = match tag {
			"str-match-join-heap-prefix-0" => tag.with_ascii_uppercased()
			"str-match-join-heap-prefix-1" => tag.concat("-one")
			_ => tag
		}
		size = joined.count_utf8_bytes()
		settled = settle!(env, strays)
		if size < 24 {
			crash "str_match_join tag is a heap string"
		}
		k!(v, settled)
	}

	## Cross-module delivery through an opaque nominal (`#13624`), a
	## tag-payload-nominal (`#13469`), a generic tuple nominal (`#13490`), a
	## recursive-field chain (`#13469`), and a `Try` helper (`#13491`).
	cross_module! : s, Env, U64, (s, U64 => r) => r
	cross_module! = |v, env, strays, k!| {
		wrapped = CtxCross.OpaqueWrap.wrap(v, env.knob).map_inner(|x| CtxCross.carry_unwrap(x, env.knob))
		pair = CtxCross.PairWrap.make(wrapped.unwrap(), env.knob)
		chained = CtxCross.Chain.wrap_one(pair.first())
		unwrapped = chained.unwrap_head() ?? crash "chained never empty"
		tried = CtxCross.try_apply(unwrapped, env.knob, |x| CtxCross.apply_generic(x, |y| pass(y, env.knob)))
		x = tried ?? crash "try_apply never fails below U64.highest"
		k!(x, settle!(env, strays))
	}

	## Defect: an alias of the value outlives the mutation.
	leak! : s, Env, U64, (s, U64 => Out(s)) => Out(s)
		where [s.is_eq : s, s -> Bool]
	leak! = |v, _env, strays, k!| {
		kept = v
		out = k!(v, strays)
		if kept != kept {
			crash "a value differs from itself"
		}
		out
	}

	## Defect: a scaffolding allocation is released one statement late.
	hold! : s, Env, U64, (s, U64 => r) => r
	hold! = |v, env, strays, k!| {
		late = Box.box(env.knob)
		settled = settle!(env, strays)
		if Box.unbox(late) != env.knob {
			crash "a box changed its payload"
		}
		k!(v, settled)
	}
}

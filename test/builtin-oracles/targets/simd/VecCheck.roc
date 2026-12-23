import pf.Fuzz
import pf.Star
import Lanes
import OraclePolicy

## The checking engine shared by the per-type SIMD targets.
##
## An operation is an `Entry`: the call under test, which returns the 128 bits
## of a vector result (or a scalar result widened to a [U128]), the format of
## that result, and a reference `model` over the exact lane values of
## [Lanes]. Each entry also lists realistic `defects`, wrong models of the
## same operation (wrapping instead of saturating, the other signedness, a
## count that is not masked, a reduction that skips the last lane, ...).
##
## `check!` measures the call alone and requires that it allocate nothing,
## compares its result with the model lane for lane, and for every defect
## whose answer differs on this input confirms that the comparison would
## reject that answer. Such an input marks the goal `mutant:<entry>/<defect>`,
## so the declared goals prove that the examples separate every defect from
## the real operation.
VecCheck :: {}.{

	## Result formats: a whole vector of lanes, or one scalar.
	Out : [Vector(Lanes.Kind), Scalar(Lanes.Kind)]

	## The inputs of one run as vectors, and the same inputs as model lanes.
	Args(v) : { a : v, b : v, c : v, count : U8, index : U64, value : I128 }
	Model : { a : List(I128), b : List(I128), c : List(I128), count : U8, index : U64, value : I128 }

	Defect : { name : Str, model : Model -> List(I128) }

	Entry(v) : { name : Str, run : Args(v) -> U128, out : Out, model : Model -> List(I128), defects : List(Defect) }

	decode : Out, U128 -> List(I128)
	decode = |out, bits| match out {
		Vector(kind) => Lanes.unpack(kind, bits)
		Scalar(kind) => [Lanes.wrap(kind, (bits % Lanes.pow2u(kind.bits)).to_i128_wrap())]
	}

	encode : Out, List(I128) -> U128
	encode = |out, lanes| match out {
		Vector(kind) => Lanes.pack(kind, lanes)
		Scalar(kind) => Lanes.pattern(kind, lanes.first() ?? 0).to_u128_wrap()
	}

	## Whether `bits` is the operation's answer on this input.
	accepts : Entry(v), Model, U128 -> Bool
	accepts = |entry, model, bits| decode(entry.out, bits) == (entry.model)(model)

	## The goals every entry declares.
	goals : List(Entry(v)) -> List(Str)
	goals = |entries| List.join(entries.map(|entry| entry.defects.map(|defect| "mutant:${entry.name}/${defect.name}")))

	## Assert that a measured call allocated nothing and left nothing alive.
	## The label is only built on failure: a heap string would itself change
	## the live count.
	pure! : Str, Str, Star.Stats, U64 => {}
	pure! = |prefix, name, stats, live| {
		now = Star.live_alloc_count!()
		if OraclePolicy.lss_violated(stats.allocs + stats.reallocs + stats.deallocs > 0 or stats.requested_bytes > 0) {
			crash "${prefix}.${name} touched the heap: ${Str.inspect(stats)}"
		}
		if now != live {
			crash "${prefix}.${name} changed the live allocation count from ${live.to_str()} to ${now.to_str()}"
		}
	}

	check! : Str, Entry(v), Args(v), Model => {}
	check! = |prefix, entry, args, model| {
		live = Star.live_alloc_count!()
		measured = Star.measure!(entry.name, || (entry.run)(args))
		pure!(prefix, entry.name, measured.stats, live)
		expected = (entry.model)(model)
		actual = decode(entry.out, measured.value)
		if actual != expected {
			crash "${prefix}.${entry.name} on ${Str.inspect(model)}: expected ${Str.inspect(expected)}, got ${Str.inspect(actual)}"
		}
		for defect in entry.defects {
			wrong = (defect.model)(model)
			if wrong != expected {
				if accepts(entry, model, encode(entry.out, wrong)) {
					crash "${prefix}.${entry.name}: the ${defect.name} defect went undetected"
				}
				Star.mark!("mutant:${entry.name}/${defect.name}")
			}
		}
		match entry.out {
			Vector(_) => {
				if expected.rev() != expected {
					if accepts(entry, model, encode(entry.out, expected.rev())) {
						crash "${prefix}.${entry.name}: reversed lanes went undetected"
					}
					Star.mark!("mutant:reversed-lanes")
				}
				dropped = expected.set(expected.len() - 1, 0) ?? expected
				if dropped != expected {
					if accepts(entry, model, encode(entry.out, dropped)) {
						crash "${prefix}.${entry.name}: a skipped last lane went undetected"
					}
					Star.mark!("mutant:dropped-last-lane")
				}
			}
			Scalar(_) => {}
		}
	}

	## The constructors and observers of one vector type, with its lane type
	## `a` and the lane format they share.
	Codec(v, a) : {
		name : Str,
		kind : Lanes.Kind,
		to_lane : I128 -> a,
		of_lane : a -> I128,
		from_list : List(a) -> Try(v, [WrongLength]),
		to_list : v -> List(a),
		splat : a -> v,
		default : () -> v,
		with_lane : v, U64, a -> v,
		get_lane : v, U64 -> a,
		to_bits : v -> U128,
		from_bits : U128 -> v,
		inspect : v -> Str,
		to_inspect : v -> Str,
	}

	## Build a vector four ways: from a list, from its bits, and by replacing
	## lanes of a splat or of the default vector one at a time.
	build : Codec(v, a), U8, List(I128) -> v
	build = |codec, route, lanes| {
		n = Lanes.count(codec.kind)
		at = |i| (codec.to_lane)(lanes.get(i) ?? 0)
		match route % 4 {
			0 => (codec.from_list)(lanes.map(codec.to_lane)) ?? crash "from_list rejected ${n.to_str()} lanes"
			1 => (codec.from_bits)(Lanes.pack(codec.kind, lanes))
			2 => {
				var $v = (codec.splat)(at(0))
				var $i = 1.U64
				while $i < n {
					$v = (codec.with_lane)($v, $i, at($i))
					$i = $i + 1
				}
				$v
			}
			_ => {
				var $v = (codec.default)()
				var $i = 0.U64
				while $i < n {
					$v = (codec.with_lane)($v, $i, at($i))
					$i = $i + 1
				}
				$v
			}
		}
	}

	## Fresh storage for each shape of a lane list.
	copy : List(a) -> List(a)
	copy = |items| items.fold(List.with_capacity(items.len()), |out, item| out.append(item))

	Shape : [Unique, Shared, Slice, Spare]

	## `from_list` reads its list. It must accept exactly the vector width in
	## every storage shape without allocating, and leave an alias intact.
	from_list! : Codec(v, a), List(I128), Shape => {} where [a.is_eq : a, a -> Bool]
	from_list! = |codec, lanes, shape| {
		items = lanes.map(codec.to_lane)
		snapshot = copy(items)
		padding = (codec.to_lane)(Lanes.highest(codec.kind))
		list = match shape {
			Unique => copy(items)
			Shared => items
			Slice => [padding, padding, padding].concat(items).append(padding).sublist({ start: 3, len: items.len() })
			Spare => copy(items).reserve(9)
		}
		live = Star.live_alloc_count!()
		measured = Star.measure!("from_list", || (codec.from_list)(list))
		if OraclePolicy.lss_violated(measured.stats.allocs + measured.stats.reallocs > 0 or measured.stats.requested_bytes > 0) {
			crash "${codec.name}.from_list allocated: ${Str.inspect(measured.stats)}"
		}
		if Star.live_alloc_count!() > live {
			crash "${codec.name}.from_list left an allocation alive"
		}
		width = Lanes.count(codec.kind)
		match measured.value {
			Ok(vector) => {
				if lanes.len() != width {
					crash "${codec.name}.from_list accepted ${lanes.len().to_str()} lanes"
				}
				if Lanes.unpack(codec.kind, (codec.to_bits)(vector)) != lanes {
					crash "${codec.name}.from_list built the wrong lanes from ${Str.inspect(shape)} storage"
				}
			}
			Err(WrongLength) => {
				if lanes.len() == width {
					crash "${codec.name}.from_list rejected ${width.to_str()} lanes"
				}
				Star.mark!("wrong length")
			}
		}
		if items != snapshot {
			crash "${codec.name}.from_list changed a shared list"
		}
	}

	## Construction and observation of one vector of lanes.
	codec! : Codec(v, a), List(I128), U8 => {} where [a.is_eq : a, a -> Bool, v.is_eq : v, v -> Bool, v.to_hash : v, Hasher -> Hasher]
	codec! = |codec, lanes, route| {
		n = Lanes.count(codec.kind)
		expected_bits = Lanes.pack(codec.kind, lanes)

		# Every list shape, and lists one lane short, one lane long, empty
		# and twice as long.
		for shape in [Unique, Shared, Slice, Spare] {
			from_list!(codec, lanes, shape)
		}
		from_list!(codec, lanes.drop_last(1), Unique)
		from_list!(codec, lanes.append(lanes.first() ?? 0), Shared)
		from_list!(codec, [], Unique)
		from_list!(codec, lanes.concat(lanes), Slice)

		# All four constructions agree, through every observer.
		var $vectors = []
		for r in [0.U8, 1, 2, 3] {
			live = Star.live_alloc_count!()
			measured = Star.measure!("build", || build(codec, r, lanes))
			if OraclePolicy.lss_violated(measured.stats.allocs + measured.stats.reallocs > 0 and r != 0) {
				crash "${codec.name} construction route ${r.to_str()} allocated"
			}
			if Star.live_alloc_count!() > live {
				crash "${codec.name} construction route ${r.to_str()} left an allocation alive"
			}
			$vectors = $vectors.append(measured.value)
		}
		vector = build(codec, route, lanes)
		for v in $vectors {
			live_to_u128_bits = Star.live_alloc_count!()
			bits = Star.measure!("to_u128_bits", || (codec.to_bits)(v))
			pure!(codec.name, "to_u128_bits", bits.stats, live_to_u128_bits)
			if bits.value != expected_bits {
				crash "${codec.name}: constructions disagree: ${bits.value.to_str()} != ${expected_bits.to_str()}"
			}
			if !(v == vector) {
				crash "${codec.name}.is_eq rejected equal vectors"
			}
		}

		# Lane observers.
		for i in (0.U64).until(n) {
			live = Star.live_alloc_count!()
			got = Star.measure!("get_lane", || (codec.get_lane)(vector, i))
			pure!(codec.name, "get_lane", got.stats, live)
			if (codec.of_lane)(got.value) != lanes.get(i) ?? 0 {
				crash "${codec.name}.get_lane(${i.to_str()}) is ${(codec.of_lane)(got.value).to_str()}"
			}
		}
		live_list = Star.live_alloc_count!()
		listed = Star.measure!("to_list", || (codec.to_list)(vector))
		if OraclePolicy.lss_violated(listed.stats.allocs + listed.stats.reallocs > 1) {
			crash "${codec.name}.to_list used ${Str.inspect(listed.stats)}"
		}
		if listed.value.map(codec.of_lane) != lanes {
			crash "${codec.name}.to_list gave ${Str.inspect(listed.value.map(codec.of_lane))}"
		}
		if listed.value.len() > 1 and lanes.rev() != lanes {
			if listed.value.rev().map(codec.of_lane) == lanes {
				crash "reversed to_list went undetected"
			}
			Star.mark!("mutant:to_list/reversed")
		}
		if Star.live_alloc_count!() > live_list + 1 {
			crash "${codec.name}.to_list left more than its result alive"
		}
		live_from_u128_bits = Star.live_alloc_count!()
		from_bits = Star.measure!("from_u128_bits", || (codec.from_bits)(expected_bits))
		pure!(codec.name, "from_u128_bits", from_bits.stats, live_from_u128_bits)
		if (codec.to_list)(from_bits.value).map(codec.of_lane) != lanes {
			crash "${codec.name}.from_u128_bits built the wrong lanes"
		}

		# A vector of one repeated lane, and the default vector.
		first = lanes.first() ?? 0
		live_splat = Star.live_alloc_count!()
		splat = Star.measure!("splat", || (codec.splat)((codec.to_lane)(first)))
		pure!(codec.name, "splat", splat.stats, live_splat)
		if Lanes.unpack(codec.kind, (codec.to_bits)(splat.value)) != List.repeat(first, n) {
			crash "${codec.name}.splat(${first.to_str()}) is wrong"
		}
		live_default = Star.live_alloc_count!()
		zero = Star.measure!("default", || (codec.default)())
		pure!(codec.name, "default", zero.stats, live_default)
		if (codec.to_bits)(zero.value) != 0 {
			crash "${codec.name}.default is not zero"
		}
		if first != 0 and n > 1 {
			# A splat that writes only lane 0.
			if [first].concat(List.repeat(0, n - 1)) == List.repeat(first, n) {
				crash "a lane-0-only splat went undetected"
			}
			Star.mark!("mutant:splat/lane-0-only")
		}

		# Both inspection paths render every lane exactly, with one heap
		# buffer at most.
		text = Lanes.inspect(codec.name, lanes)
		for (label, render) in [("Str.inspect", codec.inspect), ("to_inspect", codec.to_inspect)] {
			live = Star.live_alloc_count!()
			shown = Star.measure!(label, || render(vector))
			if OraclePolicy.lss_violated(shown.stats.allocs + shown.stats.reallocs > 1) {
				crash "${codec.name} ${label} used ${Str.inspect(shown.stats)}"
			}
			if shown.value != text {
				crash "${codec.name} ${label} gave ${shown.value}, expected ${text}"
			}
			if Star.live_alloc_count!() > live + 1 {
				crash "${codec.name} ${label} left more than its result alive"
			}
		}
		if lanes.rev() != lanes {
			if Lanes.inspect(codec.name, lanes.rev()) == text {
				crash "reversed inspection went undetected"
			}
			Star.mark!("mutant:inspect/reversed")
		}
		if text.count_utf8_bytes() > 23 {
			Star.mark!("inspect on the heap")
		}
	}

	## Equal vectors built different ways must hash alike: a `Dict` and a
	## `Set` keyed by vectors behave like the same containers keyed by lanes.
	hash! : Codec(v, a), List(I128), List(I128) => {} where [v.is_eq : v, v -> Bool, v.to_hash : v, Hasher -> Hasher]
	hash! = |codec, a, b| {
		va = build(codec, 0, a)
		vb = build(codec, 1, b)
		va2 = build(codec, 2, a)
		vb2 = build(codec, 3, b)
		same = a == b
		dict = Dict.empty().insert(va, 1.U8).insert(vb, 2)
		if dict.len() != (if (same) 1 else 2) {
			crash "${codec.name} Dict has ${dict.len().to_str()} keys"
		}
		if dict.get(va2) != Ok(if (same) 2 else 1) or dict.get(vb2) != Ok(2) {
			crash "${codec.name} Dict lookup by an equal vector failed"
		}
		set = Set.from_list([va, vb, va2, vb2])
		if set.len() != (if (same) 1 else 2) or !set.contains(va2) {
			crash "${codec.name} Set dedup failed"
		}
		if same {
			Star.mark!("equal vectors")
		} else {
			Star.mark!("different vectors")
		}
	}

	## ---- Inputs ----

	## Three vectors of composed lanes, a shift count, a lane index, a lane
	## value and a construction route.
	Case : { a : List(Lanes.Piece), b : List(Lanes.Piece), c : List(Lanes.Piece), count : Lanes.Piece, index : U8, value : Lanes.Piece, route : U8 }

	piece : Fuzz.Generator(Lanes.Piece)
	piece = { kind: Fuzz.u8_in(0, Lanes.piece_kinds - 1), raw: Fuzz.u64 }.Fuzz

	generator : Fuzz.Generator(Case)
	generator = {
		a: Fuzz.list(piece, 16),
		b: Fuzz.list(piece, 16),
		c: Fuzz.list(piece, 16),
		count: piece,
		index: Fuzz.u8,
		value: piece,
		route: Fuzz.u8_in(0, 3),
	}.Fuzz

	## Shift counts around the lane width, the byte-shift limit, the largest
	## count, and random counts.
	count_of : Lanes.Kind, Lanes.Piece -> U8
	count_of = |kind, p| match p.kind % 9 {
		0 => 0
		1 => 1
		2 => (kind.bits - 1).to_u8_wrap()
		3 => kind.bits.to_u8_wrap()
		4 => (kind.bits + 1).to_u8_wrap()
		5 => (2 * kind.bits - 1).to_u8_wrap()
		6 => 255
		7 => 16
		_ => p.raw.to_u8_wrap()
	}

	model_of : Lanes.Kind, Case -> Model
	model_of = |kind, case| {
		a = Lanes.from_pieces(kind, case.a, [])
		b = Lanes.from_pieces(kind, case.b, a)
		c = Lanes.from_pieces(kind, case.c, b)
		index = case.index.to_u64() % Lanes.count(kind)
		value = Lanes.piece(kind, case.value, a.get(index) ?? 0)
		{ a, b, c, count: count_of(kind, case.count), index, value }
	}

	args_of : Codec(v, x), Case, Model -> Args(v)
	args_of = |codec, case, model| {
		a: build(codec, case.route, model.a),
		b: build(codec, (case.route % 4) + 1, model.b),
		c: build(codec, (case.route % 4) + 2, model.c),
		count: model.count,
		index: model.index,
		value: model.value,
	}

	## Goals every per-type target declares besides its entries' defects.
	common_goals : List(Str)
	common_goals = [
		"wrong length",
		"equal vectors",
		"different vectors",
		"count 0",
		"count at width",
		"count above width",
		"mutant:reversed-lanes",
		"mutant:dropped-last-lane",
		"mutant:to_list/reversed",
		"mutant:inspect/reversed",
		"mutant:splat/lane-0-only",
	]

	run! : Codec(v, x), List(Entry(v)), Case => Fuzz.Outcome where [x.is_eq : x, x -> Bool, v.is_eq : v, v -> Bool, v.to_hash : v, Hasher -> Hasher]
	run! = |codec, entries, case| {
		if case.a.len() > 16 or case.b.len() > 16 or case.c.len() > 16 {
			return Fuzz.reject
		}
		model = model_of(codec.kind, case)
		codec!(codec, model.a, case.route)
		hash!(codec, model.a, model.b)
		args = args_of(codec, case, model)
		for entry in entries {
			check!(codec.name, entry, args, model)
		}
		if model.count == 0 {
			Star.mark!("count 0")
		} else if model.count.to_u64() == codec.kind.bits {
			Star.mark!("count at width")
		} else if model.count.to_u64() > codec.kind.bits {
			Star.mark!("count above width")
		}
		Fuzz.keep
	}

	## A deterministic stand-in for random bits.
	mix : U64, U64 -> U64
	mix = |i, j| {
		x = i.times_wrap(0x9E37_79B9_7F4A_7C15).plus_wrap(j.times_wrap(0xBF58_476D_1CE4_E5B9)).plus_wrap(0x94D0_49BB_1331_11EB)
		x.bitwise_xor(x.shr_zf_wrap(31)).times_wrap(0xD6E8_FEB8_6659_FD93)
	}

	pieces : (U64 -> U8), U64 -> List(Lanes.Piece)
	pieces = |kind_at, salt| List.repeat(0.U8, 16).map_with_index(|_, j| { kind: kind_at(j), raw: mix(salt, j) })

	uniform : U8, U8, U8 -> Case
	uniform = |a, b, c| { a: pieces(|_| a, 1), b: pieces(|_| b, 2), c: pieces(|_| c, 3), count: { kind: 1, raw: 0 }, index: 0, value: { kind: 2, raw: 0 }, route: 0 }

	## Named boundary inputs: every lane at one boundary, and families whose
	## lane kinds cycle at coprime strides so that each pair of boundary
	## pieces meets in some lane, with every count, index, value and route.
	cases : Lanes.Kind, U64 -> List((Str, Case))
	cases = |kind, mixed| {
		last = Lanes.count(kind) - 1
		at_last = |here, elsewhere| |j| if (j == last) here else elsewhere
		zeros = uniform(0, 0, 0)
		fixed = [
			("differs in the last lane", { ..zeros, a: pieces(|_| 11, 5), b: pieces(at_last(14, 13), 6) }),
			("only the last lane set", { ..zeros, a: pieces(at_last(5, 0), 7), b: pieces(at_last(0, 5), 8) }),
			("all but the last lane set", { ..zeros, a: pieces(at_last(0, 4), 9), b: pieces(at_last(4, 0), 10) }),
			("zeros", uniform(0, 0, 0)),
			("max and max", uniform(2, 2, 5)),
			("min and min", uniform(3, 3, 0)),
			("max and min", uniform(2, 3, 6)),
			("min and max", uniform(3, 2, 7)),
			("sign bits", uniform(4, 4, 2)),
			("all ones", uniform(5, 5, 3)),
			("alternating", uniform(6, 7, 5)),
			("equal lanes", uniform(11, 13, 14)),
			("neighbour lanes", uniform(10, 14, 15)),
			("lanes below", uniform(12, 15, 9)),
		]
		family = List.repeat(0.U64, mixed).map_with_index(
			|_, i| {
				n = i.to_u8_wrap()
				case = {
					a: pieces(|j| ((j + i) % 13).to_u8_wrap(), 4 * i + 1),
					b: pieces(|j| ((j * 5 + 3 * i + i // 13) % 16).to_u8_wrap(), 4 * i + 2),
					c: pieces(|j| ((j * 7 + i) % 13).to_u8_wrap(), 4 * i + 3),
					count: { kind: n % 9, raw: mix(i, 99) },
					index: n,
					value: { kind: ((i * 7) % 16).to_u8_wrap(), raw: mix(i, 98) },
					route: n % 4,
				}
				("mixed ${i.to_str()}", case)
			},
		)
		fixed.concat(family)
	}

	examples : Lanes.Kind, U64 -> List(Fuzz.Example(Case))
	examples = |kind, mixed| cases(kind, mixed).map(|(name, case)| Fuzz.example({ name, revision: "1", make: || case }))
}

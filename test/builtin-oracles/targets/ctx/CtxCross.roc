## Cross-module helpers, opaque nominals, open-row updates, recursive tag
## payloads, and polymorphic/computed method aliases shared by delivery-context
## targets.
CtxCross :: {}.{

	## Open-row record updates (`#13695`, `#13489`).
	open_set_item : { items : List(U64), ..r }, U64, U64 -> { items : List(U64), ..r }
	open_set_item = |rec, idx, val| { ..rec, items: rec.items.set(idx, val) ?? [] }

	open_append_item : { items : List(U64), ..r }, U64 -> { items : List(U64), ..r }
	open_append_item = |rec, val| { ..rec, items: rec.items.append(val) }

	open_swap_items : { items : List(U64), ..r }, U64, U64 -> { items : List(U64), ..r }
	open_swap_items = |rec, i, j| { ..rec, items: rec.items.swap(i, j) ?? [] }

	## Two-list record helper (`#13709`).
	TwoLists : { left : List(U64), right : List(U64) }

	step_two_lists : TwoLists, U64 -> TwoLists
	step_two_lists = |pair, knob| {
		ln = pair.left.len()
		rn = pair.right.len()
		next_left = if (ln == 0) pair.left else pair.left.set(knob % ln, knob) ?? []
		next_right = if (rn == 0) pair.right else pair.right.set(knob % rn, knob.plus_wrap(1)) ?? []
		{ left: next_left, right: next_right }
	}

	## Cross-module opaque nominal (`#13624`).
	OpaqueWrap(a) := { inner : a, stamp : U64 }.{
		wrap : a, U64 -> OpaqueWrap(a)
		wrap = |inner, stamp| { inner, stamp }

		unwrap : OpaqueWrap(a) -> a
		unwrap = |self| self.inner

		map_inner : OpaqueWrap(a), (a -> a) -> OpaqueWrap(a)
		map_inner = |self, f| { ..self, inner: f(self.inner) }
	}

	## Cross-module `Try` delivery (`#13491`).
	try_apply : a, U64, (a -> a) -> Try(a, [CrossStop])
	try_apply = |val, knob, f| if (knob == U64.highest) Err(CrossStop) else Ok(f(val))

	## Cross-module generic tuple nominal and generic helper (`#13490`).
	PairWrap(a, b) := [Pair(a, b)].{
		make : a, b -> PairWrap(a, b)
		make = |x, y| Pair(x, y)

		first : PairWrap(a, b) -> a
		first = |self|
			match self {
				Pair(x, _) => x
			}
	}

	apply_generic : a, (a -> a) -> a
	apply_generic = |val, f| f(val)

	## Cross-module tag-payload-nominal and recursive-field nominal (`#13469`).
	InnerBox(a) := { held : a, tag_id : U64 }.{
		make : a, U64 -> InnerBox(a)
		make = |held, tag_id| { held, tag_id }

		take : InnerBox(a) -> a
		take = |self| self.held
	}

	TagCarrier(a) : [Absent, Carried(InnerBox(a))]

	carry_unwrap : a, U64 -> a
	carry_unwrap = |val, knob| {
		carried : TagCarrier(a)
		carried = if (knob == U64.highest) Absent else Carried(InnerBox.make(val, knob))
		match carried {
			Carried(box) => InnerBox.take(box)
			Absent => crash "knob never reaches U64.highest"
		}
	}

	Chain(a) := [End, Step({ val : a, rest : Chain(a) })].{
		wrap_one : a -> Chain(a)
		wrap_one = |val| Step({ val, rest: End })

		unwrap_head : Chain(a) -> Try(a, [EmptyChain])
		unwrap_head = |chain|
			match chain {
				End => Err(EmptyChain)
				Step({ val, rest }) =>
					match rest {
						End => Ok(val)
						Step(_) => unwrap_head(rest)
					}
			}
	}

	## Cross-module nominal multi-`Dict` (`#13377`).
	DualDict(k, v) := { front : Dict(k, v), back : Dict(k, v) }.{
		init : Dict(k, v), Dict(k, v) -> DualDict(k, v)
		init = |front, back| { front, back }

		step : DualDict(k, v), k, v, k, v -> DualDict(k, v)
			where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
		step = |self, fk, fv, bk, bv| {
			front: self.front.insert(fk, fv),
			back: self.back.insert(bk, bv),
		}

		into_front : DualDict(k, v) -> Dict(k, v)
		into_front = |self| self.front
	}

	## Cross-module polymorphic & computed method aliases and non-`"{}"`
	## structural `Str.inspect` (`RM+D` #4).
	poly_eq_by_score : a, a -> Bool where [a.score : a -> U64]
	poly_eq_by_score = |lhs, rhs| lhs.score() == rhs.score()

	poly_show_override : a -> Str where [a.tag_label : a -> Str]
	poly_show_override = |x| "Cross(${x.tag_label()})"

	make_eq_by_score : U64 -> (a, a -> Bool) where [a.score : a -> U64]
	make_eq_by_score = |bias| |lhs, rhs| (lhs.score() + bias) == (rhs.score() + bias)

	make_show_override : Str -> (a -> Str) where [a.tag_label : a -> Str]
	make_show_override = |prefix| |x| "${prefix}:${x.tag_label()}"

	PolyAliasRec := { val : U64, name : Str }.{
		score : PolyAliasRec -> U64
		score = |self| self.val

		tag_label : PolyAliasRec -> Str
		tag_label = |self| self.name

		is_eq = poly_eq_by_score
		to_inspect = poly_show_override
	}

	ComputedAliasRec := { val : U64, name : Str }.{
		score : ComputedAliasRec -> U64
		score = |self| self.val

		tag_label : ComputedAliasRec -> Str
		tag_label = |self| self.name

		is_eq = make_eq_by_score(1)
		to_inspect = make_show_override("Computed")
	}

	PlainRec := { val : U64, flag : Bool }.{
		is_eq : _
	}

	MixedTag : [Tiny(U8), Wide(U8, U64), Nested([Flag(Bool, U8), Big(Str, U8)])]

	poly_eq_check : a, a -> Bool where [a.is_eq : a, a -> Bool]
	poly_eq_check = |x, y| x == y

	poly_inspect_check : a -> Str where [a.to_inspect : a -> Str]
	poly_inspect_check = |x| Str.inspect(x)

	check_method_aliases : U64 -> Bool
	check_method_aliases = |knob| {
		a : PolyAliasRec
		a = { val: knob, name: "alpha" }
		b : PolyAliasRec
		b = { val: knob, name: "beta" }
		c : ComputedAliasRec
		c = { val: knob, name: "gamma" }
		d : ComputedAliasRec
		d = { val: knob, name: "delta" }
		p : PlainRec
		p = { val: knob, flag: knob % 2 == 0 }
		t1 : MixedTag
		t1 = if (knob % 2 == 0) Nested(Flag(Bool.True, 7)) else Wide(3, knob)
		t2 : MixedTag
		t2 = if (knob % 2 == 0) Nested(Flag(Bool.True, 7)) else Wide(3, knob)
		poly_eq_check(a, b)
			and poly_inspect_check(a) == "Cross(alpha)"
			and poly_eq_check(c, d)
			and poly_inspect_check(c) == "Computed:gamma"
			and Str.inspect(p) != "{}"
			and t1 == t2
	}
}

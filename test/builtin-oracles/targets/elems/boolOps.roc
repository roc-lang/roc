app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import TryProbe
import OraclePolicy

## Bool.not, Bool.is_eq, Bool.to_hash, Bool.encode and Bool.decode.
##
## The truth-table references use only `if` on the inputs and compare
## results as U8, so they never call the functions under test. Hashing is
## observed through a key whose equality always holds: a set containing one
## key finds another exactly when their hashes agree. Bool.to_hash must
## agree with Hasher.write_bool for every salt, and True and False must
## rarely collide. Encoding and decoding go through a local format whose
## methods own a heap tag and consume a byte list, so the delegation must
## hand both over, call the format once and release nothing extra.
Case : { a : Bool, b : Bool, tag : List(U8), lead : U8, tail : List(U8), shared : Bool }

flag : Fuzz.Generator(Bool)
flag = Fuzz.map(Fuzz.u8_in(0, 1), |n| n == 1)

case_gen : Fuzz.Generator(Case)
case_gen = {
	a: flag,
	b: flag,
	tag: TryProbe.spec_gen,
	lead: Fuzz.u8,
	tail: Fuzz.list(Fuzz.u8, 40),
	shared: flag,
}.Fuzz

bit : Bool -> U8
bit = |x| if (x) 1 else 0

not_ref : Bool -> U8
not_ref = |x| if (x) 0 else 1

eq_ref : Bool, Bool -> U8
eq_ref = |x, y| if (x) (if (y) 1 else 0) else (if (y) 0 else 1)

Key := { mode : U8, salt : U64, value : Bool }.{
	is_eq : Key, Key -> Bool
	is_eq = |_, _| Bool.True

	## Mode 0 hashes with the function under test, mode 1 with the
	## documented primitive, and mode 2 is a defective hash that ignores
	## the value, kept as a witness for the collision count.
	to_hash : Key, Hasher -> Hasher
	to_hash = |k, h| {
		salted = Hasher.write_u64(h, k.salt)
		match k.mode {
			0 => Bool.to_hash(k.value, salted)
			1 => Hasher.write_bool(salted, k.value)
			_ => salted
		}
	}
}

agree : U8, U8, U64, Bool, Bool -> Bool
agree = |mode_a, mode_b, salt, x, y| Set.single(Key.{ mode: mode_a, salt, value: x }).contains(Key.{ mode: mode_b, salt, value: y })

## Salts start at a runtime offset so every hash is computed by the
## compiled program rather than folded at compile time.
salts : Case -> List(U64)
salts = |c| List.repeat(0.U64, 64).map_with_index(|_, i| i * 977 + c.lead.to_u64())

collisions : Case, U8 -> U64
collisions = |c, mode| salts(c).count_if(|s| agree(mode, mode, s, Bool.True, Bool.False))

check_logic! : Case => {}
check_logic! = |c| {
	a = c.a
	b = c.b
	before = Star.live_alloc_count!()
	n = Star.measure!("not", || Bool.not(a))
	after = Star.live_alloc_count!()
	TryProbe.verify!("not", bit(n.value) == not_ref(a), { before, after, stats: n.stats }, 0, 0)
	TryProbe.defect!("mutant:identity not", bit(a) == not_ref(a))
	if bit(!a) != not_ref(a) {
		crash "the ! operator disagreed with the truth table"
	}
	before_eq = Star.live_alloc_count!()
	e = Star.measure!("is_eq", || Bool.is_eq(a, b))
	after_eq = Star.live_alloc_count!()
	TryProbe.verify!("is_eq", bit(e.value) == eq_ref(a, b), { before: before_eq, after: after_eq, stats: e.stats }, 0, 0)
	if bit(a == b) != eq_ref(a, b) or bit(a != b) != 1 - eq_ref(a, b) {
		crash "the == or != operator disagreed with the truth table"
	}
	if !a and !b {
		TryProbe.defect!("mutant:conjunction equality", (if (a) (if (b) 1 else 0) else 0) == eq_ref(a, b))
	}
	if a and !b {
		TryProbe.defect!("mutant:constant equality", 1 == eq_ref(a, b))
	}
	Star.mark!(if (a) (if (b) "true true" else "true false") else (if (b) "false true" else "false false"))
}

check_hash! : Case => {}
check_hash! = |c| {
	for salt in salts(c) {
		if !agree(0, 1, salt, c.a, c.a) or !agree(1, 0, salt, c.b, c.b) {
			crash "Bool.to_hash disagreed with Hasher.write_bool for salt ${salt.to_str()}"
		}
	}
	real = collisions(c, 0)
	if real > 16 {
		crash "Bool.to_hash gave True and False the same hash for ${real.to_str()} of 64 salts"
	}
	if collisions(c, 2) <= 16 {
		crash "a hash that ignores the value went undetected"
	}
	Star.mark!("mutant:value ignored")
	# Hashing a Bool inside a lookup allocates nothing and frees nothing.
	set = Set.single(Key.{ mode: 0, salt: c.lead.to_u64(), value: c.a })
	probe = Key.{ mode: 0, salt: c.lead.to_u64(), value: c.a }
	before = Star.live_alloc_count!()
	found = Star.measure!("to_hash", || set.contains(probe))
	after = Star.live_alloc_count!()
	TryProbe.verify!("to_hash", found.value, { before, after, stats: found.stats }, 0, 0)
	# The set and the probe stay alive past the statement, so nothing may be released.
	if !set.contains(probe) {
		crash "the lookup set lost its key"
	}
}

Fmt := { tag : Str }.{
	encode_bool : Fmt, Bool -> Try(Str, [])
	encode_bool = |f, b| Ok(f.tag.concat(if (b) "T" else "F"))

	decode_bool : Fmt, List(U8) -> (Try(Bool, [Unrecognized]), List(U8))
	decode_bool = |_, src|
		match src {
			[84, .. as rest] => (Ok(Bool.True), rest)
			[70, .. as rest] => (Ok(Bool.False), rest)
			_ => (Err(Unrecognized), src)
		}
}

balanced : U64, U64 -> Bool
balanced = |after, wanted| after == wanted

own : Case, U64 -> U64
own = |c, n| if (c.shared) 0 else n

heap : Str -> U64
heap = |s| if (s.count_utf8_bytes() > 23) 1 else 0

check_encode! : Case => {}
check_encode! = |c|
	TryProbe.balanced!(
		"encode",
		|| {
			a = c.a
			tag = TryProbe.fence!((TryProbe.text.make)(c.tag))
			fmt = Fmt.{ tag }
			held = if (c.shared) Ok(fmt) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!("encode", || Bool.encode(a, fmt))
			after = Star.live_alloc_count!()
			prefix = Str.join_with((TryProbe.text.ref)(c.tag), "")
			expected = prefix.concat(if (a) "T" else "F")
			got = match r.value {
				Ok(s) => s
			}
			if got != expected {
				crash "Bool.encode produced ${Str.inspect(got)}, expected ${Str.inspect(expected)}"
			}
			if OraclePolicy.lss_violated(r.stats.allocs + r.stats.reallocs > 1) {
				crash "Bool.encode made ${(r.stats.allocs + r.stats.reallocs).to_str()} allocations (at most one for the encoded text)"
			}
			wanted = before + heap(expected) - own(c, (TryProbe.text.owned)(c.tag))
			if !balanced(after, wanted) {
				crash "Bool.encode left ${after.to_str()} live allocations, expected ${wanted.to_str()}"
			}
			if balanced(after + 1, wanted) {
				crash "a format the encoder never released went undetected"
			}
			Star.mark!("mutant:leaked format")
			match held {
				Ok(alias) => TryProbe.held!("encode", [alias.tag], (TryProbe.text.ref)(c.tag))
				Err(_) => Star.mark!("unique")
			}
			TryProbe.defect!("mutant:negated encoding", expected == prefix.concat(if (a) "F" else "T"))
		},
	)

## T and F decode; any other first byte, including none, is rejected with
## the source handed back untouched.
check_decode! : Case => {}
check_decode! = |c|
	TryProbe.balanced!(
		"decode",
		|| {
			lead = match c.lead % 3 {
				0 => 84
				1 => 70
				_ => c.lead
			}
			bytes = if (c.lead == 255) [] else [lead].concat(c.tail)
			src = TryProbe.fence!(bytes)
			fmt = Fmt.{ tag: "" }
			held = if (c.shared) Ok(src) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!("decode", || Bool.decode(src, fmt))
			after = Star.live_alloc_count!()
			(result, rest) = r.value
			code = match result {
				Ok(x) => bit(x)
				Err(Unrecognized) => 2
			}
			(expected_code, expected_rest) =
				if bytes.is_empty() {
					(2, [])
				} else if lead == 84 {
					(1, c.tail)
				} else if lead == 70 {
					(0, c.tail)
				} else {
					(2, bytes)
				}
			if code != expected_code or rest != expected_rest {
				crash "Bool.decode returned code ${code.to_str()} with ${rest.len().to_str()} bytes left, expected ${expected_code.to_str()} with ${expected_rest.len().to_str()}"
			}
			if OraclePolicy.lss_violated(r.stats.allocs + r.stats.reallocs != 0) or after > before {
				crash "Bool.decode allocated or retained memory: ${Str.inspect(r.stats)}, live ${before.to_str()} -> ${after.to_str()}"
			}
			match held {
				Ok(alias) => {
					if alias != bytes {
						crash "Bool.decode changed an aliased source"
					}
					Star.mark!("shared")
				}
				Err(_) => Star.mark!("unique")
			}
			if expected_code != 2 {
				TryProbe.defect!("mutant:unconsumed source", bytes == expected_rest)
			}
			Star.mark!(if (expected_code == 2) "decode rejected" else "decode accepted")
		},
	)

## Destructured Bool binder vs bare False join (#13812), mixed bare/qualified
## match, and Bool <-> [False, True] dyn_adapt coercion (RM+D #5).
destruct_join : (Bool, Bool) -> Bool
destruct_join = |pair| {
	(lhs, rhs) = pair
	if (rhs) lhs else False
}

bool_to_tags : Bool -> [False, True]
bool_to_tags = |x| if (x) True else False

tags_to_bool : [False, True] -> Bool
tags_to_bool = |t| match t {
	True => Bool.True
	False => Bool.False
}

poly_flag_row = |pick, x| if (pick) True else x

mixed_bool_match : Bool -> U8
mixed_bool_match = |x| match x {
	Bool.True => 1
	False => 0
}

check_join_adapt! : Case => {}
check_join_adapt! = |c|
	TryProbe.balanced!(
		"bool join adapt",
		|| {
			a = c.a
			b = c.b
			before = Star.live_alloc_count!()
			r = Star.measure!(
				"join adapt",
				|| {
					joined = destruct_join((a, b))
					round = tags_to_bool(bool_to_tags(joined))
					v_closed : [False, True]
					v_closed = poly_flag_row(a, False)
					v_open : [False, True, Extra(U8)]
					v_open = poly_flag_row(a, Extra(c.lead))
					open_bit = match v_open {
						True => 1.U8
						False => 0.U8
						Extra(_) => 2.U8
					}
					(round, tags_to_bool(v_closed), mixed_bool_match(round), open_bit)
				},
			)
			after = Star.live_alloc_count!()
			(joined_round, closed_round, matched_bit, open_bit) = r.value
			expected_joined = if (b) bit(a) else 0
			ok = bit(joined_round) == expected_joined and bit(closed_round) == bit(a) and matched_bit == expected_joined and open_bit == (if (a) 1 else 2)
			TryProbe.verify!("join adapt", ok, { before, after, stats: r.stats }, 0, 0)
			if a and b {
				TryProbe.defect!("mutant:bare false join", 0 == expected_joined)
			}
			Star.mark!("bool join adapt")
		},
	)

test! : Case => Fuzz.Outcome
test! = |c| {
	if c.tag.len() > 5 or c.tail.len() > 40 {
		return Fuzz.reject
	}
	check_logic!(c)
	check_hash!(c)
	check_encode!(c)
	check_decode!(c)
	check_join_adapt!(c)
	# The case stays owned here until every check is done, so no check's
	# baseline sees its blocks released by an early last use.
	kept = TryProbe.fence!(c)
	if kept.tag.len() > 5 or kept.tail.len() > 40 {
		crash "the case grew while the checks borrowed it"
	}
	Fuzz.keep
}

cases : List((Str, Case))
cases = [
	("false false", { a: Bool.False, b: Bool.False, tag: [], lead: 0, tail: [], shared: Bool.False }),
	("false true", { a: Bool.False, b: Bool.True, tag: [3], lead: 1, tail: [70], shared: Bool.True }),
	("true false", { a: Bool.True, b: Bool.False, tag: [23], lead: 2, tail: [1, 2], shared: Bool.False }),
	("true true", { a: Bool.True, b: Bool.True, tag: [24], lead: 3, tail: [84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84], shared: Bool.True }),
	("heap tag unique", { a: Bool.True, b: Bool.False, tag: [39, 30], lead: 4, tail: [0], shared: Bool.False }),
	("empty source", { a: Bool.False, b: Bool.True, tag: [22], lead: 255, tail: [], shared: Bool.True }),
	("unrecognized lead", { a: Bool.True, b: Bool.True, tag: [1], lead: 5, tail: [84], shared: Bool.False }),
]

target = Fuzz.target_with!({
	name: "elemsBool",
	examples: cases.map(|(name, value)| Fuzz.example({ name, revision: "1", make: || value })),
	generator: case_gen,
	test!,
	show: Str.inspect,
}).with_goals([
	"not",
	"is_eq",
	"to_hash",
	"encode",
	"decode",
	"decode accepted",
	"decode rejected",
	"bool join adapt",
	"false false",
	"false true",
	"true false",
	"true true",
	"shared",
	"unique",
	"mutant:identity not",
	"mutant:conjunction equality",
	"mutant:constant equality",
	"mutant:value ignored",
	"mutant:leaked format",
	"mutant:negated encoding",
	"mutant:unconsumed source",
	"mutant:extra call",
	"mutant:alias write",
	"mutant:bare false join",
])

import pf.Bench
import pf.Fuzz
import pf.Star
import pf.Target
import TextProbe

TextEdge :: {}.{
	Input : { text : Str, edge : Str }

	# The legacy seed chooses whether to retain the first operand before
	# generating the next one. Always check both retained operands.
	generate : Fuzz.Generator(Input)
	generate = |input| {
		{ value: text, state: after_text } = TextProbe.text(input)
		{ state: after_share, .. } = after_text.ratio(1, 2)
		{ value: edge, state } = TextProbe.text(after_share)
		{ value: { text, edge }, state }
	}

	inspect : List(U8), List(U8), Bool, Bool -> [Valid, FalseNegative, FalsePositive]
	inspect = |text, edge, suffix, actual| {
		long_enough = text.len() >= edge.len()
		offset = if (suffix and long_enough) text.len() - edge.len() else 0
		expected = long_enough and TextProbe.matches(text, edge, offset)
		if expected == actual {
			Valid
		} else {
			if (expected) FalseNegative else FalsePositive
		}
	}

	test! : Input, Bool, (Str, Str -> Bool) => Fuzz.Outcome
	test! = |input, suffix, predicate| {
		{ text, edge } = input
		n = text.count_utf8_bytes()
		m = edge.count_utf8_bytes()
		if n > 1024 or m > 1024 {
			return Fuzz.reject
		}
		TextProbe.boundary!(n)
		before = TextProbe.bytes(text)
		needle = TextProbe.bytes(edge)
		{ value, stats } = Star.measure!("compare", || predicate(text, edge))
		TextProbe.control!(TextProbe.none, n, stats)
		if inspect(before, needle, suffix, value) != Valid {
			crash "edge ${Str.inspect(needle)} for ${Str.inspect(before)} returned ${Str.inspect(value)}"
		}
		if m == 0 {
			if inspect(before, needle, suffix, False) != FalseNegative {
				crash "empty edge rejected"
			}
			Star.mark!("mutant:empty edge")
		} else if m > n {
			if inspect(before, needle, suffix, True) != FalsePositive {
				crash "edge longer than input accepted"
			}
			Star.mark!("mutant:longer edge")
		} else if n == m and !value {
			Star.mark!("equal length mismatch")
		}
		if value and m > 0 and m < n and inspect(before, needle, !suffix, value) == FalsePositive {
			if inspect(before, needle, suffix, False) != FalseNegative {
				crash "opposite edge checked"
			}
			Star.mark!("mutant:opposite end")
		}
		if !value and n == m + 2 and TextProbe.matches(before, needle, 1) {
			if inspect(before, needle, suffix, True) != FalsePositive {
				crash "internal match accepted as edge"
			}
			Star.mark!("mutant:contains")
		}
		if !value and n == m and m > 1 and before.drop_last(1) == needle.drop_last(1) {
			if inspect(before, needle, suffix, True) != FalsePositive {
				crash "last byte mismatch ignored"
			}
			Star.mark!("mutant:short comparison")
		}

		left = TextProbe.window(text)
		right = TextProbe.window(edge)
		left_snapshot = TextProbe.bytes(left.owner)
		right_snapshot = TextProbe.bytes(right.owner)
		view = Star.measure!("slices", || predicate(left.slice, right.slice))
		TextProbe.check_budget(TextProbe.none, view.stats)
		if inspect(before, needle, suffix, view.value) != Valid {
			crash "edge check disagreed on interior slices"
		}
		TextProbe.check(left_snapshot, left.owner)
		TextProbe.check(right_snapshot, right.owner)
		if n >= 24 and m >= 24 {
			Star.mark!("interior slice")
		}

		for kind in TextProbe.shapes {
			{ value: tv, holder: th, holder_bytes: thb } = TextProbe.shape(text, kind)
			{ value: ev, holder: eh, holder_bytes: ehb } = TextProbe.shape(edge, kind)
			shaped = Star.measure!("shape", || predicate(tv, ev))
			TextProbe.check_budget(TextProbe.none, shaped.stats)
			if inspect(before, needle, suffix, shaped.value) != Valid {
				crash "edge check disagreed on ${Str.inspect(kind)}"
			}
			TextProbe.check(thb, th)
			TextProbe.check(ehb, eh)
		}
		static_whole = "static-literal-prefix-and-suffix-text"
		static_sub = "static-literal-prefix"
		static_sub2 = "suffix-text"
		static_check = Star.measure!("static edge", || (predicate(static_whole, static_sub), predicate(static_whole, static_sub2)))
		TextProbe.check_budget(TextProbe.none, static_check.stats)
		if static_check.value != (!suffix, suffix) {
			crash "edge check disagreed on static literal"
		}

		# Guarantee a positive example even with independent random operands.
		whole = if (suffix) text.concat(edge) else edge.concat(text)
		affix = if (suffix) whole.drop_first_bytes(n) else whole.drop_last_bytes(n)
		shared = affix ?? crash "bad affix boundary"
		joined = TextProbe.bytes(whole)
		TextProbe.check(needle, shared)
		alias = Star.measure!("overlapping operands", || predicate(whole, shared))
		TextProbe.check_budget(TextProbe.none, alias.stats)
		if inspect(joined, needle, suffix, alias.value) != Valid or !alias.value {
			crash "overlapping affix missed"
		}
		TextProbe.check(joined, whole)
		TextProbe.check(before, text)
		TextProbe.check(needle, edge)
		if n > 0 and m >= 24 {
			Star.mark!("overlap")
		}
		Fuzz.keep
	}

	examples : List(Fuzz.Example(Input))
	examples = [
		Fuzz.example({ name: "both empty", revision: "1", make: || { text: "", edge: "" } }),
		Fuzz.example({ name: "empty text", revision: "1", make: || { text: "", edge: "λ" } }),
		Fuzz.example({ name: "empty edge", revision: "1", make: || { text: "λ", edge: "" } }),
		Fuzz.example({ name: "prefix only", revision: "1", make: || { text: "λ🦆tail", edge: "λ🦆" } }),
		Fuzz.example({ name: "suffix only", revision: "1", make: || { text: "headλ🦆", edge: "λ🦆" } }),
		Fuzz.example({ name: "interior only", revision: "1", make: || { text: "a世z", edge: "世" } }),
		Fuzz.example({ name: "partial longer match", revision: "1", make: || { text: "abc", edge: "abcabc" } }),
		Fuzz.example({ name: "decomposed accent", revision: "1", make: || { text: "café", edge: "café" } }),
		Fuzz.example({ name: "NUL then mismatch", revision: "1", make: || { text: TextProbe.nul.concat("é"), edge: TextProbe.nul.concat("è") } }),
		Fuzz.example({ name: "inline", revision: "1", make: || { text: TextProbe.sample(23), edge: TextProbe.sample(23) } }),
		Fuzz.example({ name: "heap", revision: "1", make: || { text: TextProbe.sample(24), edge: TextProbe.sample(24) } }),
		Fuzz.example({ name: "mismatch at byte 256", revision: "1", make: || { text: TextProbe.sample(256), edge: TextProbe.sample(255).concat("y") } }),
	]

	target : Str, Bool, (Str, Str -> Bool) -> Target
	target = |name, suffix, predicate| {
		property = Fuzz.target_with!({
			name,
			examples,
			generator: generate,
			test!: |input| test!(input, suffix, predicate),
			show: Str.inspect,
		}).with_goals(TextProbe.goals.concat(["overlap", "equal length mismatch", "mutant:empty edge", "mutant:longer edge", "mutant:opposite end", "mutant:contains", "mutant:short comparison"]))
		Star.suite([
			property,
			Bench.workload({ name: "matching edge", cases: TextProbe.sizes, setup: |n| { text: TextProbe.sample(n + 1), edge: TextProbe.sample(n) }, run: |input| predicate(input.text, input.edge), max_growth: Linear }),
		])
	}
}

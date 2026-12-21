# A string pattern's capture is a slice of the matched string's allocation and
# holds a reference to it for as long as it is used. Each case below keeps a
# capture, drops it, or holds it more than once, while the matched string
# itself is released. The host reports an allocation that is never released,
# and one released twice.
app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout

heap : U64 -> Str
heap = |i| "key${i.to_str()}=value ${i.to_str()}, padded out so that the string lives on the heap"

# The capture outlives the string it was cut from.
outlives : Str -> Str
outlives = |text| match text {
	"key${rest}" => rest
	_ => ""
}

# The capture is returned on one path and dropped on the other.
kept_on_one_path : Str, Bool -> Str
kept_on_one_path = |text, keep| match text {
	"key${rest}" => if keep rest else "dropped"
	_ => "missed"
}

# The capture is held twice.
held_twice : Str -> List(Str)
held_twice = |text| match text {
	"key${rest}" => [rest, rest]
	_ => []
}

# Two captures of one string: one is returned, the other dropped.
one_of_two : Str, Bool -> Str
one_of_two = |text, first| match text {
	"key${number}=${value}" => if first number else value
	_ => ""
}

# The capture and the string it was cut from are both kept.
with_source : Str -> List(Str)
with_source = |text| match text {
	"key${rest}" => [rest, text]
	_ => [text]
}

# Each round's capture is the next round's string.
strip : Str -> Str
strip = |text| match text {
	"key${rest}" => strip(rest)
	"0${rest}" => strip(rest)
	"=value ${rest}" => strip(rest)
	_ => text
}

# A capture is appended in every round and the string replaced.
collect : U64 -> List(Str)
collect = |count| {
	var $out = List.with_capacity(count)
	var $i = 0
	while $i < count {
		$out = match heap($i) {
			"key${rest}" => $out.append(rest)
			_ => $out
		}
		$i = $i + 1
	}
	$out
}

main! = |args| {
	# Known only when the program runs, so nothing below is folded away.
	base = if List.len(args) > 100 100 else 0
	keep = List.len(args) <= 100

	Stdout.line!("outlives: ${outlives(heap(base))}")
	Stdout.line!("kept: ${kept_on_one_path(heap(base + 1), keep)}")
	Stdout.line!("dropped: ${kept_on_one_path(heap(base + 2), !keep)}")
	Stdout.line!("held twice: ${Str.join_with(held_twice(heap(base + 3)), " | ")}")
	Stdout.line!("first of two: ${one_of_two(heap(base + 4), keep)}")
	Stdout.line!("second of two: ${one_of_two(heap(base + 5), !keep)}")
	Stdout.line!("with source: ${Str.join_with(with_source(heap(base + 6)), " | ")}")
	Stdout.line!("strip: ${strip(heap(base))}")
	Stdout.line!("collect: ${Str.join_with(collect(base + 3), " | ")}")
	Ok({})
}

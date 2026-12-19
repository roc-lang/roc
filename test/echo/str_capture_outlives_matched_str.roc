# A string pattern's capture shows part of the matched string's bytes. Each
# case below keeps a capture, by passing it on, returning it or storing it,
# while the matched string itself is released in the same arm, for strings
# on the heap and for ones short enough to be stored in place. The capture
# must keep showing the text it was cut from.

text : U64 -> Str
text = |n| {
	var $out = Str.with_capacity(n * 16)
	for i in (0.U64).until(n) {
		$out = $out.concat("word${i.to_str()} lower case, ")
	}
	$out
}

words : U64 -> Str
words = |n| {
	var $out = Str.with_capacity(n * 16)
	for i in (0.U64).until(n) {
		$out = $out.concat("word and then number ${i.to_str()}, ")
	}
	$out
}

short : U64 -> Str
short = |n| {
	var $out = ""
	for i in (0.U64).until(n) {
		$out = $out.concat("ab${i.to_str()}")
	}
	$out
}

shout : Str, List(Str) -> List(Str)
shout = |s, acc| match s {
	"word${rest}" => shout(rest, acc.append(s.with_ascii_uppercased()))
	_ => acc.append(s)
}

grow : Str, List(Str) -> List(Str)
grow = |s, acc| match s {
	"word${rest}" => grow(rest, acc.append(s.concat("!")))
	_ => acc.append(s)
}

strip : Str -> Str
strip = |s| match s {
	"word${rest}" => strip(rest)
	" and then number ${rest}" => strip(rest)
	"ab${rest}" => strip(rest)
	"0${rest}" => strip(rest)
	_ => s
}

spell : Str, List(Str) -> List(Str)
spell = |s, acc| match s {
	"ab${rest}" => spell(rest, acc.append(s.with_ascii_uppercased()))
	"0${rest}" => spell(rest, acc.append(s))
	_ => acc.append(s)
}

after_word : Str -> Str
after_word = |s| match s {
	"word${rest}" => rest
	_ => ""
}

sides : Str -> { left : Str, right : Str, size : U64 }
sides = |s| match s {
	"${left} and then ${right}" => { left, right, size: s.count_utf8_bytes() }
	_ => { left: "", right: "", size: 0 }
}

count_words : Str, U64 -> U64
count_words = |s, n| match s {
	"word and then number ${rest}" => match rest {
		"${_}, ${more}" => count_words(more, n + 1)
		_ => n + 1
	}
	_ => n
}

# A capture read only inside a loop in its arm.
repeat_len : Str -> U64
repeat_len = |s| match s {
	"${_}0${rest}" => {
		var $total = 0
		for _ in (0.U64).until(3) {
			$total = $total + rest.count_utf8_bytes()
		}
		$total
	}
	_ => 0
}

repeat_text : Str -> Str
repeat_text = |s| match s {
	"${_}0${rest}" => {
		var $out = ""
		for _ in (0.U64).until(2) {
			$out = $out.concat(rest)
		}
		$out
	}
	_ => ""
}

# Alternatives that bind one name, which the arm only measures or compares.
either_len : Str -> U64
either_len = |s| match s {
	"ab${rest}" | "word${rest}" => rest.count_utf8_bytes()
	_ => 999
}

either_starts : Str -> Bool
either_starts = |s| match s {
	"ab${rest}" | "word${rest}" => rest.starts_with("0")
	_ => Bool.False
}

main! = |args| {
	n = if List.len(args) > 100 0 else 3
	echo!("shout ${Str.inspect(shout(text(n), []))}\n")
	echo!("grow ${Str.inspect(grow(text(n), []))}\n")
	echo!("strip ${strip(words(n))}\n")
	echo!("after ${after_word(text(n)).with_ascii_uppercased()}\n")
	both = sides(words(n))
	echo!("sides ${both.size.to_str()} ${both.left.with_ascii_uppercased()}|${both.right.with_ascii_uppercased()}\n")
	echo!("count ${count_words(words(n + 4), 0).to_str()}\n")
	echo!("short strip ${strip(short(n))}\n")
	echo!("short spell ${Str.inspect(spell(short(n), []))}\n")
	echo!("loop ${repeat_len(text(n)).to_str()} ${repeat_len(short(n)).to_str()}\n")
	echo!("loop text ${repeat_text(short(n))}|${repeat_text(text(1))}\n")
	echo!("either ${either_len(short(n)).to_str()} ${either_len(text(n)).to_str()} ${either_len("q").to_str()} ${Str.inspect(either_starts(short(n)))} ${Str.inspect(either_starts(text(n)))}\n")
	Ok({})
}

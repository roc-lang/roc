app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdin
import pf.Stdout

## The capture is read only inside the loop, whose body runs in blocks the
## pattern's own block jumps to.
repeat : Str, U64 -> Str
repeat = |entry, n| match entry {
	"key=${rest}" => {
		var $out = ""
		var $i = 0
		while $i < n {
			$out = $out.concat(rest)
			$i = $i + 1
		}
		$out
	}
	_ => entry
}

## The capture is read only for its length, after the string it was matched out
## of has been handed to `concat`.
lengths : Str, Bool -> Str
lengths = |entry, both| match entry {
	"key=${rest}" => {
		longer = entry.concat("0123456789012345678901234567890123456789")
		if both {
			"${rest.count_utf8_bytes().to_str()} ${longer.count_utf8_bytes().to_str()}"
		} else {
			longer.count_utf8_bytes().to_str()
		}
	}
	_ => "no key"
}

## Two patterns share one body, so each reaches it from its own block.
value : Str -> Str
value = |entry| match entry {
	"key=${rest}" | "name:${rest}" => "<${rest}>"
	_ => "neither"
}

main! = || {
	word = Stdin.line!()
	small = "key=${word}"
	big = "key=${word}${word}${word}${word}${word}${word}"
	Stdout.line!(repeat(small, 3))
	Stdout.line!(repeat(big, 2))
	Stdout.line!(lengths(small, True))
	Stdout.line!(lengths(big, True))
	Stdout.line!(lengths(big, False))
	Stdout.line!(value(big))
	Stdout.line!(value("name:${word}"))
	Stdout.line!(value(word))
}

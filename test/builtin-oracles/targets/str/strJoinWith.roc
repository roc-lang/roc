app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import StrKit

## `Str.join_with` against byte concatenation with the separator between
## neighbours. Every element takes its own storage shape (inline, exact or
## spare heap, slices, and strings or slices whose alias or parent stays
## alive), and the list is unique, has spare capacity, is shared with a
## live alias, or is a seamless slice at a nonzero offset whose hidden
## head element is a heap string, with or without a live parent.
##
## The join requests at most one buffer for its result. It consumes the
## list: when nothing else holds the list, the list and every element
## only it held are released by the end of the call, so the number of
## live allocations changes by exactly the result's one minus those.
## Elements and lists that are still held keep their bytes.
join : List(Str), Str -> Str
join = |items, separator| Str.join_with(items, separator)

Input : { items : List(List(U8)), separator : List(U8), shapes : List(U8), list_shape : U8 }

ListKind : [Unique, Spare, SharedList, ListSlice, SharedListSlice]

list_kind : U8 -> ListKind
list_kind = |code| match code % 5 {
	0 => Unique
	1 => Spare
	2 => SharedList
	3 => ListSlice
	_ => SharedListSlice
}

list_name : ListKind -> Str
list_name = |kind| match kind {
	Unique => "unique list"
	Spare => "spare list"
	SharedList => "shared list"
	ListSlice => "list slice"
	SharedListSlice => "shared list slice"
}

element_kind : List(U8), U64 -> StrKit.Kind
element_kind = |shapes, index| StrKit.kind_of(if (shapes.is_empty()) 0 else shapes.get(index % shapes.len()) ?? 0)

## Whether releasing the list releases this element's allocation.
owned_allocation : StrKit.Kind, U64 -> Bool
owned_allocation = |kind, n| match kind {
	Fresh => n >= 24
	Spare => True
	Slice => n > 0
	Shared | SharedSlice => False
}

model : List(List(U8)), List(U8) -> List(U8)
model = |items, separator| {
	var $out = []
	var $first = True
	for item in items {
		if !$first {
			$out = $out.concat(separator)
		}
		$out = $out.concat(item)
		$first = False
	}
	$out
}

head_element : List(U8)
head_element = "a hidden head element on the heap".to_utf8()

Built : { list : List(Str), list_holder : List(Str), holders : List(StrKit.Held), freed : U64 }

## Elements in their shapes, inside a list in its shape. `freed` counts the
## allocations that consuming the list must release. The hidden head is
## built from runtime bytes so that it is a real allocation rather than
## compile-time static data. Dropping the only element of a unique list
## releases that element at once and keeps an empty list.
build : List(List(U8)), List(U8), ListKind, List(U8) -> Built
build = |items, shapes, kind, salt| {
	var $strs = List.with_capacity(items.len() + (if (kind == Spare) 8 else 1))
	if kind == ListSlice or kind == SharedListSlice {
		$strs = $strs.append(StrKit.fresh(head_element.concat(salt)))
	}
	var $holders = []
	var $freed = 0
	var $i = 0
	for item in items {
		element = element_kind(shapes, $i)
		{ value, held } = StrKit.shape(item, element)
		$strs = $strs.append(value)
		$holders = $holders.append(held)
		if owned_allocation(element, item.len()) {
			$freed = $freed + 1
		}
		$i = $i + 1
	}
	strs = $strs
	match kind {
		Unique | Spare => { list: strs, list_holder: [], holders: $holders, freed: $freed + 1 }
		SharedList => { list: strs, list_holder: strs, holders: $holders, freed: 0 }
		ListSlice => { list: strs.drop_first(1), list_holder: [], holders: $holders, freed: if (items.is_empty()) 1 else $freed + 2 }
		SharedListSlice => { list: strs.drop_first(1), list_holder: strs, holders: $holders, freed: 0 }
	}
}

Outcome : [Correct, WrongLength, WrongBytes, CorruptElement, Leaked, OverReleased, OverBudget]

judge : List(U8), List(U8), Bool, Star.Stats, U64, U64 -> Outcome
judge = |expected, actual, intact, stats, result_allocs, freed| {
	before = stats.entry_live_allocs
	after = stats.exit_live_allocs
	if actual.len() != expected.len() {
		WrongLength
	} else if actual != expected {
		WrongBytes
	} else if !intact {
		CorruptElement
	} else if after + freed > before + result_allocs {
		Leaked
	} else if after + freed < before + result_allocs {
		OverReleased
	} else if StrKit.over({ calls: result_allocs, bytes: if (result_allocs == 0) 0 else expected.len() + 8, live: result_allocs }, stats) != Within {
		OverBudget
	} else {
		Correct
	}
}

test! : Input => Fuzz.Outcome
test! = |input| {
	items = input.items
	if items.len() > 64 or items.any(|item| item.len() > 256 or !StrKit.valid(item)) or input.separator.len() > 64 or !StrKit.valid(input.separator) {
		return Fuzz.reject
	}
	kind = list_kind(input.list_shape)
	expected = model(items, input.separator)
	n = expected.len()
	StrKit.boundary!(n)
	Star.mark!(list_name(kind))
	{ list, list_holder, holders, freed } = build(items, input.shapes, kind, input.separator)
	holder_snapshot = list_holder.map(StrKit.bytes_of)
	separator = StrKit.fresh(input.separator)
	result_allocs = if (n >= 24) 1 else 0
	{ value: result, stats } = Star.measure!("join_with", || join(list, separator))
	actual = StrKit.bytes_of(result)
	intact = holders.all(StrKit.holder_intact) and list_holder.map(StrKit.bytes_of) == holder_snapshot
	outcome = judge(expected, actual, intact, stats, result_allocs, freed)
	if outcome != Correct {
		crash "join_with(${Str.inspect(items)}, ${Str.inspect(input.separator)}) on ${list_name(kind)}: ${Str.inspect(outcome)}, got ${Str.inspect(actual)}, released ${freed.to_str()}, stats ${Str.inspect(stats)}"
	}
	grown = result.concat("!")
	if StrKit.bytes_of(grown) != expected.append('!') or !holders.all(StrKit.holder_intact) {
		crash "growing the joined string changed it or an element"
	}
	# The separator is borrowed: it is still alive, and still the same.
	if StrKit.bytes_of(separator) != input.separator {
		crash "the separator changed"
	}

	count = items.len()
	if count == 0 {
		Star.mark!("no elements")
	} else if count == 1 {
		Star.mark!("one element")
	} else {
		Star.mark!("several elements")
	}
	if freed >= 2 and kind != Unique {
		Star.mark!("releases owned elements")
	}
	if items.len() >= 2 and holders.any(|held| !held.holder_bytes.is_empty()) {
		Star.mark!("shared elements")
	}
	if count >= 2 and !input.separator.is_empty() {
		Star.mark!("separator between")
		# Each mutant changes the joined bytes; the judge must say so.
		without = items.fold([], List.concat)
		if judge(expected, without, True, stats, result_allocs, freed) == Correct {
			crash "a missing separator went undetected"
		}
		Star.mark!("mutant:missing separator")
		if judge(expected, expected.concat(input.separator), True, stats, result_allocs, freed) == Correct {
			crash "a trailing separator went undetected"
		}
		Star.mark!("mutant:trailing separator")
		reversed = model(items.rev(), input.separator)
		if reversed != expected {
			if judge(expected, reversed, True, stats, result_allocs, freed) == Correct {
				crash "reversed elements went undetected"
			}
			Star.mark!("mutant:reversed elements")
		}
	}
	if count >= 1 and !(items.last() ?? []).is_empty() {
		if judge(expected, model(items.drop_last(1), input.separator), True, stats, result_allocs, freed) == Correct {
			crash "a dropped last element went undetected"
		}
		Star.mark!("mutant:dropped last element")
	}
	if freed >= 1 {
		# A join that kept the list, or freed one allocation too many.
		if judge(expected, actual, True, { ..stats, exit_live_allocs: stats.exit_live_allocs + 1 }, result_allocs, freed) != Leaked {
			crash "a leaked list went undetected"
		}
		Star.mark!("mutant:leaked list")
	}
	if judge(expected, actual, False, stats, result_allocs, freed) != CorruptElement {
		crash "a corrupted element went undetected"
	}
	Star.mark!("mutant:corrupt element")
	StrKit.resource_controls!(if (n >= 24) { calls: 1, bytes: n + 8, live: 1 } else StrKit.none, n)
	Fuzz.keep
}

ex : Str, List(Str), Str, List(U8), U8 -> Fuzz.Example(Input)
ex = |name, items, separator, shapes, list_shape| Fuzz.example({ name, revision: "1", make: || { items: items.map(Str.to_utf8), separator: separator.to_utf8(), shapes, list_shape } })

long : Str
long = "a heap element of thirty-two by"

property = Fuzz.target_with!({
	name: "strJoinWith",
	generator: { items: Fuzz.list(StrKit.text(6), 12), separator: StrKit.text(3), shapes: Fuzz.bytes, list_shape: Fuzz.u8 }.Fuzz,
	examples: [
		ex("empty list", [], ",", [], 0),
		ex("empty list slice", [], ",", [], 3),
		ex("one element", ["one"], ", ", [0], 0),
		ex("one heap element", [long], ", ", [0], 0),
		ex("documented", ["one", "two", "three"], ", ", [0], 0),
		ex("empty separator", ["1", "2", "3", "4"], "", [0, 1], 1),
		ex("empty elements", ["", "", ""], "-", [0], 2),
		ex("inline limit", ["abcdefghijk", "lmnopqrstuv"], "w", [0], 0),
		ex("heap boundary", ["abcdefghijk", "lmnopqrstuvw"], "x", [0], 0),
		ex("owned heap elements", [long, long, long], "|", [0, 1, 2], 0),
		ex("shared heap elements", [long, long], "|", [3, 4], 0),
		ex("spare list", [long, "b", long], "::", [1, 0, 2], 1),
		ex("shared list", [long, "b", long], "::", [0, 3], 2),
		ex("list slice", [long, "b", long], "::", [0, 1, 2, 3, 4], 3),
		ex("shared list slice", [long, "b", long], "::", [2], 4),
		ex("multibyte", ["世", "界", "🦆"], "é", [2], 3),
	],
	test!,
	show: Str.inspect,
}).with_goals(
	StrKit.boundary_goals.concat([
		"unique list",
		"spare list",
		"shared list",
		"list slice",
		"shared list slice",
		"no elements",
		"one element",
		"several elements",
		"releases owned elements",
		"shared elements",
		"separator between",
		"mutant:missing separator",
		"mutant:trailing separator",
		"mutant:reversed elements",
		"mutant:dropped last element",
		"mutant:leaked list",
		"mutant:corrupt element",
		"mutant:extra copy",
		"mutant:extra call",
	]),
)

target = Star.suite([
	property,
	Bench.workload({ name: "many short", cases: StrKit.sizes, setup: |n| List.repeat("ab", n), run: |items| join(items, ","), max_growth: Linear }),
	Bench.workload({ name: "few long", cases: StrKit.sizes, setup: |n| List.repeat(StrKit.sample(n), 4), run: |items| join(items, ", "), max_growth: Linear }),
])

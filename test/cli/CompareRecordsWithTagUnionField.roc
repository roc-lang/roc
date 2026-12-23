# Comparing two records reads the lists of a record nested in the payload of a
# tag union field, and then a number that follows the field.

Plan : { names : List(U64), rules : [Fixed({ offset : I64 }), Rules({ rest : List(U64), spans : { ends : List(U64), starts : List(U64) }, year : I64 })], tail : U64 }

multiples : U64, U64 -> List(U64)
multiples = |count, factor| {
	var $out = []
	for item in 0.U64..<count {
		$out = $out.append(item * factor)
	}
	$out
}

make : U64 -> Plan
make = |n| {
	rules = if (n > 100) Fixed({ offset: 3 }) else Rules({ rest: multiples(n, 3), spans: { ends: multiples(n, 5), starts: multiples(n, 7) }, year: 2024 })
	{ names: [n, 1, 2], rules, tail: n }
}

same_after_round_trip : U64 -> Bool
same_after_round_trip = |n| {
	first = make(n)
	second = make(first.tail)
	first == second
}

expect same_after_round_trip(5)
expect same_after_round_trip(6)

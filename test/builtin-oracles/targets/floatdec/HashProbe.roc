## `Hasher` is opaque, so two hashes are compared through a probe key whose
## equality always holds (the technique of elems/setHash.roc):
## `Set.single(a).contains(b)` finds `b` exactly when the two hashes select
## the same bucket and fingerprint. Equal hashes are always found; different
## hashes are found with probability about 1/2048 per trial, so inequality
## is a count over salted trials.
HashProbe :: {}.{
	Probe(a) := { value : a, salt : U64, hash : (a, Hasher -> Hasher) }.{
		is_eq : Probe(a), Probe(a) -> Bool
		is_eq = |_, _| Bool.True

		to_hash : Probe(a), Hasher -> Hasher
		to_hash = |probe, hasher| (probe.hash)(probe.value, Hasher.write_u64(hasher, probe.salt))
	}

	trials : U64
	trials = 32

	## Salted trials in which `b`'s hash was found in a table holding `a`'s.
	agreements : (a, Hasher -> Hasher), a, (a, Hasher -> Hasher), a, U64 -> U64
	agreements = |hash_a, a, hash_b, b, salt| {
		var $found = 0
		var $s = 0
		while $s < trials {
			table = Set.single(Probe.{ value: a, salt: salt.plus_wrap($s), hash: hash_a })
			if table.contains(Probe.{ value: b, salt: salt.plus_wrap($s), hash: hash_b }) {
				$found = $found + 1
			}
			$s = $s + 1
		}
		$found
	}

	Hashes : [Equal, Different, Mixed]

	## Equal hashes agree in every trial; different hashes in at most a few.
	classify : U64 -> Hashes
	classify = |n| if (n == trials) Equal else if (n <= 8) Different else Mixed
}

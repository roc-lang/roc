# `Key`'s methods never read `items`, so the specialized lookup leaves the
# list's item type out. A record holding such a list still compiles, and the
# lookup finds a key exactly when the salts match.
Key(a) := { salt : U64, items : List(a) }.{
    is_eq : Key(a), Key(a) -> Bool
    is_eq = |_, _| True

    to_hash : Key(a), Hasher -> Hasher
    to_hash = |key, hasher| hasher.write_u64(key.salt)
}

found : U64, U64 -> Bool
found = |stored_salt, probe_salt| {
    set = Set.empty().insert(Key.{ salt: stored_salt, items: [1.U8] })
    set.contains(Key.{ salt: probe_salt, items: [2.U8] })
}

expect found(1, 1)

expect !found(1, 2)

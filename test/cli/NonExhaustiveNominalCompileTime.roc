## Matches and destructures of non-exhaustive nominal types whose values are
## known at compile time.
NonExhaustiveNominalCompileTime := {}

Origin := [ListMap, IterMap, ..]

Single := [Only(U64), ..]

# Names every declared tag but has no default branch: an error even though the
# value is known, since the type may gain tags whatever the value is.
every_tag = match Origin.ListMap {
    ListMap => "list map"
    IterMap => "iter map"
}

# Misses the tag the value has: reported once, by evaluation.
missing_tag = match Origin.IterMap {
    ListMap => "list map"
}

# Has a default branch: accepted, and evaluates to "other".
with_default = match Origin.IterMap {
    ListMap => "list map"
    _ => "other"
}

# A destructure is decided by the value, like any other refutable destructure.
Only(n) = Single.Only(3)

expect with_default == "other"
expect n == 3

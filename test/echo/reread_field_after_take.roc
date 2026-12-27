# A record field read again after an earlier read of the same field reads the
# value that earlier read bound. When the earlier read moves the field out of
# a dying record, every later read must still see the field's original value,
# whether the earlier read's binding was mutated, handed back by a failed
# checked update, or never used. The lists come from the argument list so no
# stage can fold them away.
Pair : { items : List(U64), extra : List(U64) }

make : U64 -> Pair
make = |n| { items: [1, 2, 3 + n], extra: [n] }

# The first read is consumed by an update that keeps nothing for the caller,
# so the second read must not observe the update.
set_then_reread : Pair -> { updated : List(U64), original : List(U64) }
set_then_reread = |pair| {
    p = pair.items
    updated = match List.set(p, 0, 99) {
        Ok(list) => list
        Err(_) => []
    }
    { updated, original: pair.items }
}

# The second read comes before the update of the first, which must not
# change what the second read holds.
reread_then_set : Pair -> { updated : List(U64), original : List(U64) }
reread_then_set = |pair| {
    p = pair.items
    original = pair.items
    updated = match List.set(p, 0, 99) {
        Ok(list) => list
        Err(_) => []
    }
    { updated, original }
}

# The shape from the issue: the in-bounds path updates the first read, and
# the failed update and the out-of-bounds path read the field again.
set_or_reread : Pair, U64 -> List(U64)
set_or_reread = |pair, i| {
    p = pair.items
    if i < List.len(p) {
        match List.set(p, i, 7) {
            Ok(updated) => updated
            Err(_) => pair.items
        }
    } else {
        pair.items
    }
}

# A record whose only refcounted field is the one read twice.
Single : { items : List(U64), n : U64 }

make_single : U64 -> Single
make_single = |n| { items: [1, 2, 3 + n], n }

set_or_reread_single : Single, U64 -> List(U64)
set_or_reread_single = |single, i| {
    p = single.items
    if i < List.len(p) {
        match List.set(p, i, 7) {
            Ok(updated) => updated
            Err(_) => single.items
        }
    } else {
        single.items
    }
}

# The later read is only borrowed, after the update consumed the first read.
set_then_borrow : Pair -> { updated : List(U64), first : U64 }
set_then_borrow = |pair| {
    p = pair.items
    updated = match List.set(p, 0, 99) {
        Ok(list) => list
        Err(_) => []
    }
    first = match List.first(pair.items) {
        Ok(value) => value
        Err(_) => 0
    }
    { updated, first }
}

# The record is used whole after the first read, so that read cannot take the
# field, and the later read reads the record again.
set_after_whole_use : Pair -> { updated : List(U64), whole : Pair, again : List(U64) }
set_after_whole_use = |pair| {
    p = pair.items
    whole = pair
    again = pair.items
    updated = match List.set(p, 0, 42) {
        Ok(list) => list
        Err(_) => []
    }
    { updated, whole, again }
}

main! = |args| {
    n = List.len(args)
    both = set_then_reread(make(n))
    in_bounds = set_or_reread(make(n), 1)
    out_of_bounds = set_or_reread(make(n), 10)
    declined = set_after_whole_use(make(n))
    before = reread_then_set(make(n))
    echo!("${Str.inspect(both.updated)} ${Str.inspect(both.original)} ${Str.inspect(in_bounds)} ${Str.inspect(out_of_bounds)}\n")
    echo!("${Str.inspect(declined.updated)} ${Str.inspect(declined.whole.items)} ${Str.inspect(declined.again)}\n")
    echo!("${Str.inspect(before.updated)} ${Str.inspect(before.original)}\n")
    single_in = set_or_reread_single(make_single(n), 1)
    single_out = set_or_reread_single(make_single(n), 10)
    borrowed = set_then_borrow(make(n))
    echo!("${Str.inspect(single_in)} ${Str.inspect(single_out)} ${Str.inspect(borrowed.updated)} ${Str.inspect(borrowed.first)}\n")
    Ok({})
}

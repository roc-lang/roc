# The absolute difference between 1e20 and -1e20 is 2e20, which does not fit
# in a Dec, so Dec.abs_diff must crash on overflow rather than returning a
# negative value.
overflow : List(Str) -> Dec
overflow = |args| {
    x : Dec
    x = if args.len() == 999999 { 1 } else { 100000000000000000000 }

    Dec.abs_diff(x, -100000000000000000000)
}

main! = |args| Ok(overflow(args))

# The absolute difference between Dec.lowest and 0 does not fit in a Dec, so
# Dec.abs_diff must crash on overflow rather than returning a negative value.
overflow : List(Str) -> Dec
overflow = |args| {
    x : Dec
    x = if args.len() == 999999 { 1 } else { Dec.lowest }

    Dec.abs_diff(x, 0)
}

main! = |args| Ok(overflow(args))

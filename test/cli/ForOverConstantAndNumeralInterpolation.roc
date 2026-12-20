# Iterating an interpolation that mixes an unannotated string constant with a
# numeral is ill-typed. `roc check` must report the type errors without
# crashing, at every specialization strategy.
v1 = ""
v = {
    for _ in "${v1}${7}" {}
}

main! = |_| Ok({})

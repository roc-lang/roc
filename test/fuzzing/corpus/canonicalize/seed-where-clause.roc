show : a -> Str where [a.to_inspect : a -> Str]
show = |x| x.to_inspect()

same : a, a -> Bool where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
same = |x, y| Set.single(x).contains(y)

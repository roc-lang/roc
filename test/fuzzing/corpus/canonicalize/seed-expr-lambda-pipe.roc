f = |x, y| x + y * 2
g = [1, 2, 3].map(|n| f(n, 1))
h = g->List.len()

app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/15161
# `push` matches the two tag unions around the record's list and appends to it.
# `run` never uses the record again, so `push` appends in place even though the
# record also holds `log`, and the bytes `n` steps allocate grow linearly in n.
Tree : [Has([Has(List(U64)), Gone]), Gone]

State : { tree : Tree, log : List(U64) }

# Recursive, so that it stays a separate function under every lowering policy.
push : State, U64, U64 -> List(U64)
push = |s, item, k|
	if k == 0 {
		match s.tree {
			Has(Has(items)) => if s.log.len() > 1000 [] else items.append(item)
			_ => []
		}
	} else {
		push(s, item, k - 1)
	}

run : State, U64 -> State
run = |s, n| if n == 0 s else run({ tree: Has(Has(push(s, n, 1))), log: [n] }, n - 1)

probe : U64 -> U64
probe = |n|
	match run({ tree: Has(Has([])), log: [] }, n).tree {
		Has(Has(items)) => items.len()
		_ => 0
	}

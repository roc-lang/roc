Indirect :: [].{
	items : List(U8) -> Iter(U8)
	items = |xs| Unbounded.repeat(xs)
}

import Unbounded

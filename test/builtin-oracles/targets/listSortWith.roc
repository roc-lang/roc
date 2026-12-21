app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import SortKeys

target = SortKeys.target("listSortWith", False, Direct(16), |items|
	List.sort_with(items, SortKeys.compare))

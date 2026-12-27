app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import SortKeys

target = SortKeys.target("listSortWithReversed", True, Direct(16), |items|
	List.sort_with_reversed(items, SortKeys.compare))

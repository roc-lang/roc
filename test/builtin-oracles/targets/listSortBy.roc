app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import SortKeys

target = SortKeys.target("listSortBy", False, Projected, |items|
	List.sort_by(items, |item| item.key))

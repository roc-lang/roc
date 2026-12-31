Inspection := [Token].{
	to_inspect : Inspection -> Str
	to_inspect = |x| Render.show(x)
}

import Render

GrowLambda :: [].{
	in_lambda : U64 -> List(U8)
	in_lambda = |n| {
		var $out = []
		while $out.len() < n {
			grow = |x| {
				$out = $out.append(x)
				x
			}
			_ = grow(1)
		}
		$out
	}
}

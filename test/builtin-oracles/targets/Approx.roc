import pf.Star

Approx :: {}.{
	Verdict : [Correct, FalsePositive, FalseNegative]

	check : Bool, Bool -> Verdict
	check = |expected, actual|
		if expected == actual {
			Correct
		} else if actual {
			FalsePositive
		} else {
			FalseNegative
		}

	# Called only after the original observation passed check. Requiring the
	# direction of failure pins the model's answer on each named example.
	mutant! : Str, Bool, Bool, Verdict => {}
	mutant! = |goal, expected, faulty, failure| {
		if check(expected, faulty) != failure {
			crash "wrong verdict for ${goal}"
		}
		Star.mark!(goal)
	}
}

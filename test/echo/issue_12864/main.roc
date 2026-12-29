# Two modules' functions return the same string literal, so a build's
# executable holds the literal's bytes once.
import LabelsA
import LabelsB

main! = |args| {
	n = args.len()
	echo!("${LabelsA.describe(n)}\n${LabelsB.describe(n)}\n")
	Ok({})
}

import Good
import Missing
import Sibling

bad : U64
bad = "app error"

uses : Missing.Kind -> U64
uses = |kind| Missing.count(kind) + Good.n

main! = |_args| {
	Echo.line!("the rest still runs")
	Ok({})
}

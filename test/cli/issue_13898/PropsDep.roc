## Dependency module for LiteralDefaultForeign.roc: declares a literal
## default that a consuming module omits.
import Sig

PropsDep(ctx) := {
	title : Sig(ctx) ?? "Save",
}.{}

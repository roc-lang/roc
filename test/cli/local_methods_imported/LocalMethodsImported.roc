# Each codec here is built in this module, by selecting a method of a type that
# another module declares in a function body. That method's scheme names every
# requirement it reads, the enclosing function's included.
LocalMethodsImported :: [].{}

import LocalMethodsImportedLib

Job := [Pending].{
	status : Job -> Str
	status = |_| "cv"

	label : Job -> Str
	label = |_| "lb"
}

Other := { name : Str }.{
	status : Other -> Str
	status = |other| other.name

	label : Other -> Str
	label = |_| "other"
}

expect LocalMethodsImportedLib.direct(Job.Pending)("a") == Ok("aTcv")
expect LocalMethodsImportedLib.direct(Other.{ name: "n" })("a") == Ok("aTn")
expect LocalMethodsImportedLib.through_sibling(Job.Pending)("a") == Ok("aTcv")
expect LocalMethodsImportedLib.through_sibling(Other.{ name: "n" })("a") == Ok("aTn")
expect LocalMethodsImportedLib.through_nested(Job.Pending)("a") == Ok("aT1cvscvlb")
expect LocalMethodsImportedLib.through_nested(Other.{ name: "n" })("a") == Ok("aT1nsnother")
expect LocalMethodsImportedLib.through_name(Job.Pending)("a") == Ok("aTcv")
expect LocalMethodsImportedLib.through_name(Other.{ name: "n" })("a") == Ok("aTn")

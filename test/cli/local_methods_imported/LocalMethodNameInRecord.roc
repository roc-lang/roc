# A record's codec reaches a method that is a name for a function, in a type
# another module declares in a function body.
LocalMethodNameInRecord :: [].{}

import LocalMethodsImportedLib

Job := [Pending].{
	status : Job -> Str
	status = |_| "cv"
}

expect LocalMethodsImportedLib.through_name_in_record(Job.Pending)("a") == Ok("aTcv")

# This module and the one declaring the formats each import one module, so each
# is the second module of its own checking environment after its import.
LocalFormatImporting :: [].{}

import LocalFormatImportingLib

Job := [Pending, Failed].{
	label : Job -> Str
	label = |job| match job {
		Pending => "pending"
		Failed => "failed"
	}
}

expect LocalFormatImportingLib.encode_name(Job.Pending, "abc") == Ok("pendingname=abc!0")

expect LocalFormatImportingLib.encode_wrapped(Job.Failed)("<") == Ok("<failed!")

expect {
	encode = |job| LocalFormatImportingLib.encode_wrapped(job)
	encode(Job.Pending)("<") == Ok("<pending!")
}

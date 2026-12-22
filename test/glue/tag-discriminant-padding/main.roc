platform "glue-tag-discriminant-padding"
	requires { unused : {} -> {} }
	exposes []
	packages {}
	provides {
		"entry_0": entry_0,
	}
	targets: {}

entry_0 : {} -> Try(Dec, Str)
entry_0 = |_| Ok(0.0.Dec)

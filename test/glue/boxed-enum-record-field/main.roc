platform "glue-boxed-enum-record-field"
	requires {
		main! : () => { x : Box([A, B]), y : I32 }
	}
	exposes []
	packages {}
	provides {
		"roc_main": main_for_host!,
	}
	targets: {}

main_for_host! : () => { x : Box([A, B]), y : I32 }
main_for_host! = main!

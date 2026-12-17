# META
~~~ini
description=Every platform header keyword is recognized in the header while the same words remain names in the body
type=file
~~~
# SOURCE
~~~roc
platform ""
    requires { main : I64 }
    exposes []
    packages {}
    provides { "roc_main": main_for_host }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

main_for_host : I64
main_for_host = {
    exposes = { targets: 1, provides: 2 }
    main + exposes.targets + exposes.provides
}
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
KwPlatform,StringStart,StringPart,StringEnd,
KwRequires,OpenCurly,LowerIdent,OpColon,UpperIdent,CloseCurly,
KwExposes,OpenSquare,CloseSquare,
KwPackages,OpenCurly,CloseCurly,
KwProvides,OpenCurly,StringStart,StringPart,StringEnd,OpColon,LowerIdent,CloseCurly,
KwTargets,OpColon,OpenCurly,
LowerIdent,OpColon,StringStart,StringPart,StringEnd,Comma,
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,OpenSquare,LowerIdent,CloseSquare,CloseCurly,Comma,
CloseCurly,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,OpenCurly,
LowerIdent,OpAssign,OpenCurly,LowerIdent,OpColon,Int,Comma,LowerIdent,OpColon,Int,CloseCurly,
LowerIdent,OpPlus,LowerIdent,NoSpaceDotLowerIdent,OpPlus,LowerIdent,NoSpaceDotLowerIdent,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(platform (name "")
		(requires
			(requires-entry
				(type-aliases)
				(entrypoint "main")
				(ty (name "I64"))))
		(exposes)
		(packages)
		(provides
			(symbol-map-entry (symbol "roc_main") (func "main_for_host"))))
	(statements
		(s-type-anno (name "main_for_host")
			(ty (name "I64")))
		(s-decl
			(p-ident (raw "main_for_host"))
			(e-block
				(statements
					(s-decl
						(p-ident (raw "exposes"))
						(e-record
							(field (field "targets")
								(e-int (raw "1")))
							(field (field "provides")
								(e-int (raw "2")))))
					(e-binop (op "+")
						(e-binop (op "+")
							(e-ident (raw "main"))
							(e-field-access
								(receiver
									(e-ident (raw "exposes")))
								(segment (mode "required") (field "targets"))))
						(e-field-access
							(receiver
								(e-ident (raw "exposes")))
							(segment (mode "required") (field "provides")))))))))
~~~
# FORMATTED
~~~roc
platform ""
	requires {
		main : I64
	}
	exposes []
	packages {}
	provides { "roc_main": main_for_host }
	targets: {
		inputs_dir: "targets/",
		x64glibc: { inputs: [app] },
	}

main_for_host : I64
main_for_host = {
	exposes = { targets: 1, provides: 2 }
	main + exposes.targets + exposes.provides
}
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "main_for_host"))
		(e-block
			(s-let
				(p-assign (ident "exposes"))
				(e-record
					(fields
						(field (name "targets")
							(e-num (value "1")))
						(field (name "provides")
							(e-num (value "2"))))))
			(e-dispatch-call (method "plus") (constraint-fn-var 235)
				(receiver
					(e-dispatch-call (method "plus") (constraint-fn-var 235)
						(receiver
							(e-lookup-required
								(required-ident "main")))
						(args
							(e-field-access
								(receiver
									(e-lookup-local
										(p-assign (ident "exposes"))))
								(segments
									(segment (name "targets") (mode "required")))))))
				(args
					(e-field-access
						(receiver
							(e-lookup-local
								(p-assign (ident "exposes"))))
						(segments
							(segment (name "provides") (mode "required")))))))
		(annotation
			(ty-lookup (name "I64") (builtin)))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "I64")))
	(expressions
		(expr (type "I64"))))
~~~

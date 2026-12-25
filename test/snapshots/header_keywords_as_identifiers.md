# META
~~~ini
description=Words that are keywords only in a mod header are ordinary names everywhere else: as defs, lambda arguments, pattern bindings, record fields and field accessors
type=file
~~~
# SOURCE
~~~roc
app [main!] { pf: platform "../basic-cli/main.roc" }

targets = [1, 2, 3]

platform = "windows"

combine = |exposes, requires| exposes + requires

pick = |record| match record {
    { provides, app } => combine(provides, app)
}

rec = { app: 1, package: 2, packages: 3 }

main! = |_| {
    hosted = rec.package
    total = pick({ provides: 1, app: 2 })
    _ = (targets, platform, hosted, total, rec.app, rec.packages)
    {}
}
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
KwApp,OpenSquare,LowerIdent,CloseSquare,OpenCurly,LowerIdent,OpColon,KwPlatform,StringStart,StringPart,StringEnd,CloseCurly,
LowerIdent,OpAssign,OpenSquare,Int,Comma,Int,Comma,Int,CloseSquare,
LowerIdent,OpAssign,StringStart,StringPart,StringEnd,
LowerIdent,OpAssign,OpBar,LowerIdent,Comma,LowerIdent,OpBar,LowerIdent,OpPlus,LowerIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,KwMatch,LowerIdent,OpenCurly,
OpenCurly,LowerIdent,Comma,LowerIdent,CloseCurly,OpFatArrow,LowerIdent,NoSpaceOpenRound,LowerIdent,Comma,LowerIdent,CloseRound,
CloseCurly,
LowerIdent,OpAssign,OpenCurly,LowerIdent,OpColon,Int,Comma,LowerIdent,OpColon,Int,Comma,LowerIdent,OpColon,Int,CloseCurly,
LowerIdent,OpAssign,OpBar,Underscore,OpBar,OpenCurly,
LowerIdent,OpAssign,LowerIdent,NoSpaceDotLowerIdent,
LowerIdent,OpAssign,LowerIdent,NoSpaceOpenRound,OpenCurly,LowerIdent,OpColon,Int,Comma,LowerIdent,OpColon,Int,CloseCurly,CloseRound,
Underscore,OpAssign,OpenRound,LowerIdent,Comma,LowerIdent,Comma,LowerIdent,Comma,LowerIdent,Comma,LowerIdent,NoSpaceDotLowerIdent,Comma,LowerIdent,NoSpaceDotLowerIdent,CloseRound,
OpenCurly,CloseCurly,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(app
		(provides
			(exposed-lower-ident
				(text "main!")))
		(record-field (name "pf")
			(e-string
				(e-string-part (raw "../basic-cli/main.roc"))))
		(packages
			(record-field (name "pf")
				(e-string
					(e-string-part (raw "../basic-cli/main.roc"))))))
	(statements
		(s-decl
			(p-ident (raw "targets"))
			(e-list
				(e-int (raw "1"))
				(e-int (raw "2"))
				(e-int (raw "3"))))
		(s-decl
			(p-ident (raw "platform"))
			(e-string
				(e-string-part (raw "windows"))))
		(s-decl
			(p-ident (raw "combine"))
			(e-lambda
				(args
					(p-ident (raw "exposes"))
					(p-ident (raw "requires")))
				(e-binop (op "+")
					(e-ident (raw "exposes"))
					(e-ident (raw "requires")))))
		(s-decl
			(p-ident (raw "pick"))
			(e-lambda
				(args
					(p-ident (raw "record")))
				(e-match
					(e-ident (raw "record"))
					(branches
						(branch
							(p-record
								(field (name "provides") (rest false))
								(field (name "app") (rest false)))
							(e-apply
								(e-ident (raw "combine"))
								(e-ident (raw "provides"))
								(e-ident (raw "app"))))))))
		(s-decl
			(p-ident (raw "rec"))
			(e-record
				(field (field "app")
					(e-int (raw "1")))
				(field (field "package")
					(e-int (raw "2")))
				(field (field "packages")
					(e-int (raw "3")))))
		(s-decl
			(p-ident (raw "main!"))
			(e-lambda
				(args
					(p-underscore))
				(e-block
					(statements
						(s-decl
							(p-ident (raw "hosted"))
							(e-field-access
								(receiver
									(e-ident (raw "rec")))
								(segment (mode "required") (field "package"))))
						(s-decl
							(p-ident (raw "total"))
							(e-apply
								(e-ident (raw "pick"))
								(e-record
									(field (field "provides")
										(e-int (raw "1")))
									(field (field "app")
										(e-int (raw "2"))))))
						(s-decl
							(p-underscore)
							(e-tuple
								(e-ident (raw "targets"))
								(e-ident (raw "platform"))
								(e-ident (raw "hosted"))
								(e-ident (raw "total"))
								(e-field-access
									(receiver
										(e-ident (raw "rec")))
									(segment (mode "required") (field "app")))
								(e-field-access
									(receiver
										(e-ident (raw "rec")))
									(segment (mode "required") (field "packages")))))
						(e-record)))))))
~~~
# FORMATTED
~~~roc
app [main!] { pf: platform "../basic-cli/main.roc" }

targets = [1, 2, 3]

platform = "windows"

combine = |exposes, requires| exposes + requires

pick = |record| match record {
	{ provides, app } => combine(provides, app)
}

rec = { app: 1, package: 2, packages: 3 }

main! = |_| {
	hosted = rec.package
	total = pick({ provides: 1, app: 2 })
	_ = (targets, platform, hosted, total, rec.app, rec.packages)
	{}
}
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "targets"))
		(e-list
			(elems
				(e-num (value "1"))
				(e-num (value "2"))
				(e-num (value "3")))))
	(d-let
		(p-assign (ident "platform"))
		(e-string
			(e-literal (string "windows"))))
	(d-let
		(p-assign (ident "combine"))
		(e-lambda
			(args
				(p-assign (ident "exposes"))
				(p-assign (ident "requires")))
			(e-dispatch-call (method "plus") (constraint-fn-var 282)
				(receiver
					(e-lookup-local
						(p-assign (ident "exposes"))))
				(args
					(e-lookup-local
						(p-assign (ident "requires")))))))
	(d-let
		(p-assign (ident "pick"))
		(e-lambda
			(args
				(p-assign (ident "record")))
			(e-match
				(match
					(cond
						(e-lookup-local
							(p-assign (ident "record"))))
					(branches
						(branch
							(patterns
								(pattern (degenerate false)
									(p-record-destructure
										(destructs
											(record-destruct (label "provides") (ident "provides")
												(required
													(p-assign (ident "provides"))))
											(record-destruct (label "app") (ident "app")
												(required
													(p-assign (ident "app"))))))))
							(value
								(e-call (constraint-fn-var 288)
									(e-lookup-local
										(p-assign (ident "combine")))
									(e-lookup-local
										(p-assign (ident "provides")))
									(e-lookup-local
										(p-assign (ident "app")))))))))))
	(d-let
		(p-assign (ident "rec"))
		(e-record
			(fields
				(field (name "app")
					(e-num (value "1")))
				(field (name "package")
					(e-num (value "2")))
				(field (name "packages")
					(e-num (value "3"))))))
	(d-let
		(p-assign (ident "main!"))
		(e-lambda
			(args
				(p-underscore))
			(e-block
				(s-let
					(p-assign (ident "hosted"))
					(e-field-access
						(receiver
							(e-lookup-local
								(p-assign (ident "rec"))))
						(segments
							(segment (name "package") (mode "required")))))
				(s-let
					(p-assign (ident "total"))
					(e-call (constraint-fn-var 298)
						(e-lookup-local
							(p-assign (ident "pick")))
						(e-record
							(fields
								(field (name "provides")
									(e-num (value "1")))
								(field (name "app")
									(e-num (value "2")))))))
				(s-let
					(p-underscore)
					(e-tuple
						(elems
							(e-lookup-local
								(p-assign (ident "targets")))
							(e-lookup-local
								(p-assign (ident "platform")))
							(e-lookup-local
								(p-assign (ident "hosted")))
							(e-lookup-local
								(p-assign (ident "total")))
							(e-field-access
								(receiver
									(e-lookup-local
										(p-assign (ident "rec"))))
								(segments
									(segment (name "app") (mode "required"))))
							(e-field-access
								(receiver
									(e-lookup-local
										(p-assign (ident "rec"))))
								(segments
									(segment (name "packages") (mode "required")))))))
				(e-empty_record)))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "List(Dec)"))
		(patt (type "Str"))
		(patt (type "a, a -> a where [a.plus : a, a -> a]"))
		(patt (type "{ app: a, provides: a } -> a where [a.plus : a, a -> a]"))
		(patt (type "{ app: Dec, package: Dec, packages: Dec }"))
		(patt (type "_arg -> {}")))
	(expressions
		(expr (type "List(Dec)"))
		(expr (type "Str"))
		(expr (type "a, a -> a where [a.plus : a, a -> a]"))
		(expr (type "{ app: a, provides: a } -> a where [a.plus : a, a -> a]"))
		(expr (type "{ app: Dec, package: Dec, packages: Dec }"))
		(expr (type "_arg -> {}"))))
~~~

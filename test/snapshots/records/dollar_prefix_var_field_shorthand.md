# META
~~~ini
description=The `var $name` record pattern field shorthand binds each field to a new var, in declarations and lambda parameters, and a punned $name field reassigns a var already in scope
type=snippet
~~~
# SOURCE
~~~roc
counters : U64 -> { $foo : U64, $bar : U64 }
counters = |n| {
	{ var $foo, var $bar } = { $foo: 1, $bar: 2 }
	$foo = $foo + n
	$bar = $bar * $foo
	{ $foo, $bar } = { $foo: $bar, $bar: $foo }
	{ $foo, $bar }
}

bump : { $count : U64, step : U64 } -> U64
bump = |{ var $count, step }| {
	$count = $count + step
	$count
}

renamed : { $foo : U64, $bar : U64 } -> U64
renamed = |record| {
	{ $foo: var $total, $bar: bar } = record
	$total = $total + bar
	$total
}
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,OpArrow,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
OpenCurly,KwVar,LowerIdent,Comma,KwVar,LowerIdent,CloseCurly,OpAssign,OpenCurly,LowerIdent,OpColon,Int,Comma,LowerIdent,OpColon,Int,CloseCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,LowerIdent,
LowerIdent,OpAssign,LowerIdent,OpStar,LowerIdent,
OpenCurly,LowerIdent,Comma,LowerIdent,CloseCurly,OpAssign,OpenCurly,LowerIdent,OpColon,LowerIdent,Comma,LowerIdent,OpColon,LowerIdent,CloseCurly,
OpenCurly,LowerIdent,Comma,LowerIdent,CloseCurly,
CloseCurly,
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,CloseCurly,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,OpenCurly,KwVar,LowerIdent,Comma,LowerIdent,CloseCurly,OpBar,OpenCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,LowerIdent,
LowerIdent,
CloseCurly,
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,CloseCurly,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
OpenCurly,LowerIdent,OpColon,KwVar,LowerIdent,Comma,LowerIdent,OpColon,LowerIdent,CloseCurly,OpAssign,LowerIdent,
LowerIdent,OpAssign,LowerIdent,OpPlus,LowerIdent,
LowerIdent,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "counters")
			(ty-fn
				(ty (name "U64"))
				(ty-record
					(anno-record-field (name "$foo")
						(ty (name "U64")))
					(anno-record-field (name "$bar")
						(ty (name "U64"))))))
		(s-decl
			(p-ident (raw "counters"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-block
					(statements
						(s-decl
							(p-record
								(field (name "$foo") (rest false)
									(p-var-ident (raw "$foo")))
								(field (name "$bar") (rest false)
									(p-var-ident (raw "$bar"))))
							(e-record
								(field (field "$foo")
									(e-int (raw "1")))
								(field (field "$bar")
									(e-int (raw "2")))))
						(s-decl
							(p-ident (raw "$foo"))
							(e-binop (op "+")
								(e-ident (raw "$foo"))
								(e-ident (raw "n"))))
						(s-decl
							(p-ident (raw "$bar"))
							(e-binop (op "*")
								(e-ident (raw "$bar"))
								(e-ident (raw "$foo"))))
						(s-decl
							(p-record
								(field (name "$foo") (rest false))
								(field (name "$bar") (rest false)))
							(e-record
								(field (field "$foo")
									(e-ident (raw "$bar")))
								(field (field "$bar")
									(e-ident (raw "$foo")))))
						(e-record
							(field (field "$foo"))
							(field (field "$bar")))))))
		(s-type-anno (name "bump")
			(ty-fn
				(ty-record
					(anno-record-field (name "$count")
						(ty (name "U64")))
					(anno-record-field (name "step")
						(ty (name "U64"))))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "bump"))
			(e-lambda
				(args
					(p-record
						(field (name "$count") (rest false)
							(p-var-ident (raw "$count")))
						(field (name "step") (rest false))))
				(e-block
					(statements
						(s-decl
							(p-ident (raw "$count"))
							(e-binop (op "+")
								(e-ident (raw "$count"))
								(e-ident (raw "step"))))
						(e-ident (raw "$count"))))))
		(s-type-anno (name "renamed")
			(ty-fn
				(ty-record
					(anno-record-field (name "$foo")
						(ty (name "U64")))
					(anno-record-field (name "$bar")
						(ty (name "U64"))))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "renamed"))
			(e-lambda
				(args
					(p-ident (raw "record")))
				(e-block
					(statements
						(s-decl
							(p-record
								(field (name "$foo") (rest false)
									(p-var-ident (raw "$total")))
								(field (name "$bar") (rest false)
									(p-ident (raw "bar"))))
							(e-ident (raw "record")))
						(s-decl
							(p-ident (raw "$total"))
							(e-binop (op "+")
								(e-ident (raw "$total"))
								(e-ident (raw "bar"))))
						(e-ident (raw "$total"))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "counters"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-block
				(s-let
					(p-record-destructure
						(destructs
							(record-destruct (label "$foo") (ident "$foo")
								(sub-pattern
									(p-var-assign (ident "$foo"))))
							(record-destruct (label "$bar") (ident "$bar")
								(sub-pattern
									(p-var-assign (ident "$bar"))))))
					(e-record
						(fields
							(field (name "$foo")
								(e-num (value "1")))
							(field (name "$bar")
								(e-num (value "2"))))))
				(s-reassign
					(p-var-assign (ident "$foo"))
					(e-dispatch-call (method "plus") (constraint-fn-var 302)
						(receiver
							(e-lookup-local
								(p-var-assign (ident "$foo"))))
						(args
							(e-lookup-local
								(p-assign (ident "n"))))))
				(s-reassign
					(p-var-assign (ident "$bar"))
					(e-dispatch-call (method "times") (constraint-fn-var 304)
						(receiver
							(e-lookup-local
								(p-var-assign (ident "$bar"))))
						(args
							(e-lookup-local
								(p-var-assign (ident "$foo"))))))
				(s-reassign
					(p-record-destructure
						(destructs
							(record-destruct (label "$foo") (ident "$foo")
								(required
									(p-var-assign (ident "$foo"))))
							(record-destruct (label "$bar") (ident "$bar")
								(required
									(p-var-assign (ident "$bar"))))))
					(e-record
						(fields
							(field (name "$foo")
								(e-lookup-local
									(p-var-assign (ident "$bar"))))
							(field (name "$bar")
								(e-lookup-local
									(p-var-assign (ident "$foo")))))))
				(e-record
					(fields
						(field (name "$foo")
							(e-lookup-local
								(p-var-assign (ident "$foo"))))
						(field (name "$bar")
							(e-lookup-local
								(p-var-assign (ident "$bar"))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "U64") (builtin))
				(ty-record
					(field (field "$foo")
						(ty-lookup (name "U64") (builtin)))
					(field (field "$bar")
						(ty-lookup (name "U64") (builtin)))))))
	(d-let
		(p-assign (ident "bump"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "$count") (ident "$count")
							(sub-pattern
								(p-var-assign (ident "$count"))))
						(record-destruct (label "step") (ident "step")
							(required
								(p-assign (ident "step")))))))
			(e-block
				(s-reassign
					(p-var-assign (ident "$count"))
					(e-dispatch-call (method "plus") (constraint-fn-var 302)
						(receiver
							(e-lookup-local
								(p-var-assign (ident "$count"))))
						(args
							(e-lookup-local
								(p-assign (ident "step"))))))
				(e-lookup-local
					(p-var-assign (ident "$count")))))
		(annotation
			(ty-fn (effectful false)
				(ty-record
					(field (field "$count")
						(ty-lookup (name "U64") (builtin)))
					(field (field "step")
						(ty-lookup (name "U64") (builtin))))
				(ty-lookup (name "U64") (builtin)))))
	(d-let
		(p-assign (ident "renamed"))
		(e-lambda
			(args
				(p-assign (ident "record")))
			(e-block
				(s-let
					(p-record-destructure
						(destructs
							(record-destruct (label "$foo") (ident "$foo")
								(sub-pattern
									(p-var-assign (ident "$total"))))
							(record-destruct (label "$bar") (ident "$bar")
								(sub-pattern
									(p-assign (ident "bar"))))))
					(e-lookup-local
						(p-assign (ident "record"))))
				(s-reassign
					(p-var-assign (ident "$total"))
					(e-dispatch-call (method "plus") (constraint-fn-var 302)
						(receiver
							(e-lookup-local
								(p-var-assign (ident "$total"))))
						(args
							(e-lookup-local
								(p-assign (ident "bar"))))))
				(e-lookup-local
					(p-var-assign (ident "$total")))))
		(annotation
			(ty-fn (effectful false)
				(ty-record
					(field (field "$foo")
						(ty-lookup (name "U64") (builtin)))
					(field (field "$bar")
						(ty-lookup (name "U64") (builtin))))
				(ty-lookup (name "U64") (builtin))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "U64 -> { $bar: U64, $foo: U64 }"))
		(patt (type "{ $count: U64, step: U64 } -> U64"))
		(patt (type "{ $bar: U64, $foo: U64 } -> U64")))
	(expressions
		(expr (type "U64 -> { $bar: U64, $foo: U64 }"))
		(expr (type "{ $count: U64, step: U64 } -> U64"))
		(expr (type "{ $bar: U64, $foo: U64 } -> U64"))))
~~~

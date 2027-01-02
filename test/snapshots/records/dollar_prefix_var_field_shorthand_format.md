# META
~~~ini
description=Formatting the `var $name` record pattern field shorthand keeps it shorthand and keeps its comments
type=snippet
~~~
# SOURCE
~~~roc
f = |first, second| {
	{var   $foo,var $bar} = first
	{
		# leading
		var $baz, # after baz
		var # between
			$qux,
		$quux: var $other,
	} = second
	$foo + $bar + $baz + $qux + $other
}
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,LowerIdent,Comma,LowerIdent,OpBar,OpenCurly,
OpenCurly,KwVar,LowerIdent,Comma,KwVar,LowerIdent,CloseCurly,OpAssign,LowerIdent,
OpenCurly,
KwVar,LowerIdent,Comma,
KwVar,
LowerIdent,Comma,
LowerIdent,OpColon,KwVar,LowerIdent,Comma,
CloseCurly,OpAssign,LowerIdent,
LowerIdent,OpPlus,LowerIdent,OpPlus,LowerIdent,OpPlus,LowerIdent,OpPlus,LowerIdent,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "f"))
			(e-lambda
				(args
					(p-ident (raw "first"))
					(p-ident (raw "second")))
				(e-block
					(statements
						(s-decl
							(p-record
								(field (name "$foo") (rest false)
									(p-var-ident (raw "$foo")))
								(field (name "$bar") (rest false)
									(p-var-ident (raw "$bar"))))
							(e-ident (raw "first")))
						(s-decl
							(p-record
								(field (name "$baz") (rest false)
									(p-var-ident (raw "$baz")))
								(field (name "$qux") (rest false)
									(p-var-ident (raw "$qux")))
								(field (name "$quux") (rest false)
									(p-var-ident (raw "$other"))))
							(e-ident (raw "second")))
						(e-binop (op "+")
							(e-binop (op "+")
								(e-binop (op "+")
									(e-binop (op "+")
										(e-ident (raw "$foo"))
										(e-ident (raw "$bar")))
									(e-ident (raw "$baz")))
								(e-ident (raw "$qux")))
							(e-ident (raw "$other")))))))))
~~~
# FORMATTED
~~~roc
f = |first, second| {
	{ var $foo, var $bar } = first
	{
		# leading
		var $baz, # after baz
		var # between
			$qux,
		$quux: var $other,
	} = second
	$foo + $bar + $baz + $qux + $other
}
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "f"))
		(e-lambda
			(args
				(p-assign (ident "first"))
				(p-assign (ident "second")))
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
					(e-lookup-local
						(p-assign (ident "first"))))
				(s-let
					(p-record-destructure
						(destructs
							(record-destruct (label "$baz") (ident "$baz")
								(sub-pattern
									(p-var-assign (ident "$baz"))))
							(record-destruct (label "$qux") (ident "$qux")
								(sub-pattern
									(p-var-assign (ident "$qux"))))
							(record-destruct (label "$quux") (ident "$quux")
								(sub-pattern
									(p-var-assign (ident "$other"))))))
					(e-lookup-local
						(p-assign (ident "second"))))
				(e-dispatch-call (method "plus") (constraint-fn-var 242)
					(receiver
						(e-dispatch-call (method "plus") (constraint-fn-var 241)
							(receiver
								(e-dispatch-call (method "plus") (constraint-fn-var 240)
									(receiver
										(e-dispatch-call (method "plus") (constraint-fn-var 239)
											(receiver
												(e-lookup-local
													(p-var-assign (ident "$foo"))))
											(args
												(e-lookup-local
													(p-var-assign (ident "$bar"))))))
									(args
										(e-lookup-local
											(p-var-assign (ident "$baz"))))))
							(args
								(e-lookup-local
									(p-var-assign (ident "$qux"))))))
					(args
						(e-lookup-local
							(p-var-assign (ident "$other")))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "{ $bar: a, $foo: a }, { $baz: a, $quux: a, $qux: a } -> a where [a.plus : a, a -> a]")))
	(expressions
		(expr (type "{ $bar: a, $foo: a }, { $baz: a, $quux: a, $qux: a } -> a where [a.plus : a, a -> a]"))))
~~~

# META
~~~ini
description=A local function defined by anything but a plain lambda, and a local value holding a function, may not refer to themselves
type=snippet
~~~
# SOURCE
~~~roc
same = |f| f

Thing := { call : {} -> [Again(Thing), Done] }

run = |x| {
    count = same(|n| if n == 0.U64 0.U64 else count(n - 1) + 1)
    thing : Thing
    thing = { call: |{}| Again(thing) }
    (count(x), thing)
}
~~~
# EXPECTED
INVALID RECURSION - local_recursive_definitions.md:6:47:6:52
RECURSIVE VALUE - local_recursive_definitions.md:8:32:8:37
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Invalid Recursion")
		(region (start 6 47) (end 6 52))
		(headline
			(reflow "The local function ")
			(annotated symbol-unqualified "count")
			(reflow " calls itself")
			(reflow ", but it is not defined using a plain lambda."))
		(document
			(source-region (file "local_recursive_definitions.md") (start 6 47) (end 6 52) (annotation error) (line-text "    count = same(|n| if n == 0.U64 0.U64 else count(n - 1) + 1)"))
			(line-break)
			(reflow "Recursive functions must always be defined either at the top level or as plain lambdas.")
			(line-break)
			(line-break)
			(annotated underline "Tip:")
			(reflow " Wrap the definition in a lambda that passes its argument on, like this:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "count = |arg| same(|n| if n == 0.U64 0.U64 else count(n - 1) + 1)(arg)")
			(annotation-end)))
	(report
		(severity runtime_error)
		(title "Recursive Value")
		(region (start 8 32) (end 8 37))
		(headline
			(reflow "The value ")
			(annotated symbol-unqualified "thing")
			(reflow " references itself, but it is not a function:"))
		(document
			(source-region (file "local_recursive_definitions.md") (start 8 32) (end 8 37) (annotation error) (line-text "    thing = { call: |{}| Again(thing) }"))
			(line-break)
			(reflow "Only functions may refer to themselves."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,
UpperIdent,OpColonEqual,OpenCurly,LowerIdent,OpColon,OpenCurly,CloseCurly,OpArrow,OpenSquare,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,Comma,UpperIdent,CloseSquare,CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
LowerIdent,OpAssign,LowerIdent,NoSpaceOpenRound,OpBar,LowerIdent,OpBar,KwIf,LowerIdent,OpEquals,Int,NoSpaceDotUpperIdent,Int,NoSpaceDotUpperIdent,KwElse,LowerIdent,NoSpaceOpenRound,LowerIdent,OpBinaryMinus,Int,CloseRound,OpPlus,Int,CloseRound,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,OpenCurly,LowerIdent,OpColon,OpBar,OpenCurly,CloseCurly,OpBar,UpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,CloseCurly,
OpenRound,LowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,Comma,LowerIdent,CloseRound,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "same"))
			(e-lambda
				(args
					(p-ident (raw "f")))
				(e-ident (raw "f"))))
		(s-type-decl
			(header (name "Thing")
				(args))
			(ty-record
				(anno-record-field (name "call")
					(ty-fn
						(ty-record)
						(ty-tag-union
							(tags
								(ty-apply
									(ty (name "Again"))
									(ty (name "Thing")))
								(ty (name "Done"))))))))
		(s-decl
			(p-ident (raw "run"))
			(e-lambda
				(args
					(p-ident (raw "x")))
				(e-block
					(statements
						(s-decl
							(p-ident (raw "count"))
							(e-apply
								(e-ident (raw "same"))
								(e-lambda
									(args
										(p-ident (raw "n")))
									(e-if-then-else
										(e-binop (op "==")
											(e-ident (raw "n"))
											(e-typed-int (raw "0") (type "U64")))
										(e-typed-int (raw "0") (type "U64"))
										(e-binop (op "+")
											(e-apply
												(e-ident (raw "count"))
												(e-binop (op "-")
													(e-ident (raw "n"))
													(e-int (raw "1"))))
											(e-int (raw "1")))))))
						(s-type-anno (name "thing")
							(ty (name "Thing")))
						(s-decl
							(p-ident (raw "thing"))
							(e-record
								(field (field "call")
									(e-lambda
										(args
											(p-record))
										(e-apply
											(e-tag (raw "Again"))
											(e-ident (raw "thing")))))))
						(e-tuple
							(e-apply
								(e-ident (raw "count"))
								(e-ident (raw "x")))
							(e-ident (raw "thing")))))))))
~~~
# FORMATTED
~~~roc
same = |f| f

Thing := { call : {} -> [Again(Thing), Done] }

run = |x| {
	count = same(|n| if (n == 0.U64) 0.U64 else count(n - 1) + 1)
	thing : Thing
	thing = { call: |{}| Again(thing) }
	(count(x), thing)
}
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "same"))
		(e-lambda
			(args
				(p-assign (ident "f")))
			(e-lookup-local
				(p-assign (ident "f")))))
	(d-let
		(p-assign (ident "run"))
		(e-lambda
			(args
				(p-assign (ident "x")))
			(e-block
				(s-let
					(p-assign (ident "count"))
					(e-call (constraint-fn-var 271)
						(e-lookup-local
							(p-assign (ident "same")))
						(e-lambda
							(args
								(p-assign (ident "n")))
							(e-if
								(if-branches
									(if-branch
										(e-method-eq (negated "false")
											(lhs
												(e-lookup-local
													(p-assign (ident "n"))))
											(rhs
												(e-typed-int (value "0") (type "U64"))))
										(e-typed-int (value "0") (type "U64"))))
								(if-else
									(e-runtime-error (tag "erroneous_value_expr")
										(e-runtime-error (tag "erroneous_value_expr"))))))))
				(s-let
					(p-assign (ident "thing"))
					(e-record
						(fields
							(field (name "call")
								(e-lambda
									(args
										(p-record-destructure
											(destructs)))
									(e-runtime-error (tag "erroneous_value_expr")))))))
				(e-tuple
					(elems
						(e-call (constraint-fn-var 280)
							(e-lookup-local
								(p-assign (ident "count")))
							(e-lookup-local
								(p-assign (ident "x"))))
						(e-lookup-local
							(p-assign (ident "thing"))))))))
	(s-nominal-decl
		(ty-header (name "Thing"))
		(ty-record
			(field (field "call")
				(ty-fn (effectful false)
					(ty-record)
					(ty-tag-union
						(ty-tag-name (name "Again")
							(ty-lookup (name "Thing") (local)))
						(ty-tag-name (name "Done"))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "a -> a"))
		(patt (type "U64 -> (U64, Thing)")))
	(type_decls
		(nominal (type "Thing")
			(ty-header (name "Thing"))))
	(expressions
		(expr (type "a -> a"))
		(expr (type "U64 -> (U64, Thing)"))))
~~~

# META
~~~ini
description=A destructuring reassignment that fails to type-check binds none of its new names, so their later uses are retired along with it, while the reassigned var keeps its earlier value
type=snippet
~~~
# SOURCE
~~~roc
f : U64 -> U64
f = |n| {
	var $x = n
	(a, $x) = (1.U64, "s")
	a + $x
}
~~~
# EXPECTED
TYPE MISMATCH - reassign_destructure_type_error.md:4:20:4:23
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 4 20) (end 4 23))
		(headline
			(reflow "This string literal is being used where a non-string type is needed."))
		(document
			(source-region (file "reassign_destructure_type_error.md") (start 4 20) (end 4 23) (annotation error) (line-text "\t(a, $x) = (1.U64, \"s\")"))
			(line-break)
			(reflow "Other code expects this to have the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "U64")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "String literals can only have the type")
			(reflow " ")
			(annotated code "Str")
			(reflow ", or another type with a")
			(reflow " ")
			(annotated code "from_quote")
			(reflow " ")
			(reflow "method."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,LowerIdent,
OpenRound,LowerIdent,Comma,LowerIdent,CloseRound,OpAssign,OpenRound,Int,NoSpaceDotUpperIdent,Comma,StringStart,StringPart,StringEnd,CloseRound,
LowerIdent,OpPlus,LowerIdent,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "f")
			(ty-fn
				(ty (name "U64"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "f"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-block
					(statements
						(s-var (name "$x")
							(e-ident (raw "n")))
						(s-decl
							(p-tuple
								(p-ident (raw "a"))
								(p-ident (raw "$x")))
							(e-tuple
								(e-typed-int (raw "1") (type "U64"))
								(e-string
									(e-string-part (raw "s")))))
						(e-binop (op "+")
							(e-ident (raw "a"))
							(e-ident (raw "$x")))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "f"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-block
				(s-var
					(p-var-assign (ident "$x"))
					(e-lookup-local
						(p-assign (ident "n"))))
				(s-reassign
					(p-tuple
						(patterns
							(p-assign (ident "a"))
							(p-var-assign (ident "$x"))))
					(e-tuple
						(elems
							(e-typed-int (value "1") (type "U64"))
							(e-runtime-error (tag "erroneous_value_expr")))))
				(e-dispatch-call (method "plus") (constraint-fn-var 225)
					(receiver
						(e-lookup-local
							(p-assign (ident "a"))))
					(args
						(e-lookup-local
							(p-var-assign (ident "$x")))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "U64 -> U64")))
	(expressions
		(expr (type "U64 -> U64"))))
~~~

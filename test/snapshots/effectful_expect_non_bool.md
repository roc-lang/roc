# META
~~~ini
description=The body of an expect! must be a Bool
type=snippet
~~~
# SOURCE
~~~roc
next! : U64 => U64
next! = |n| n + 1

expect! next!(1)
~~~
# EXPECTED
TYPE MISMATCH - effectful_expect_non_bool.md:4:9:4:17
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 4 9) (end 4 17))
		(headline
			(reflow "This")
			(reflow " ")
			(annotated code "expect")
			(reflow " ")
			(reflow "statement must evaluate to a")
			(reflow " ")
			(annotated code "Bool")
			(reflow " ")
			(reflow "– either")
			(reflow " ")
			(annotated code "True")
			(reflow " ")
			(reflow "or")
			(reflow " ")
			(annotated code "False")
			(reflow "."))
		(document
			(source-region (file "effectful_expect_non_bool.md") (start 4 9) (end 4 17) (annotation error) (line-text "expect! next!(1)"))
			(line-break)
			(reflow "It is:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "U64")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "But I need this to be a")
			(reflow " ")
			(annotated code "Bool")
			(reflow " ")
			(reflow "value."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,OpFatArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,OpPlus,Int,
KwExpectBang,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "next!")
			(ty-fn
				(ty (name "U64"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "next!"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-binop (op "+")
					(e-ident (raw "n"))
					(e-int (raw "1")))))
		(s-expect-effectful
			(e-apply
				(e-ident (raw "next!"))
				(e-int (raw "1"))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "next!"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-dispatch-call (method "plus") (constraint-fn-var 253)
				(receiver
					(e-lookup-local
						(p-assign (ident "n"))))
				(args
					(e-num (value "1")))))
		(annotation
			(ty-fn (effectful true)
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin)))))
	(s-expect-effectful
		(e-runtime-error (tag "erroneous_value_expr"))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "U64 => U64")))
	(expressions
		(expr (type "U64 => U64"))))
~~~

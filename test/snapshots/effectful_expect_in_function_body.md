# META
~~~ini
description=expect! is only allowed at the top level
type=snippet
~~~
# SOURCE
~~~roc
next! : U64 => U64
next! = |n| {
	expect! n > 0
	n + 1
}
~~~
# EXPECTED
EFFECTFUL EXPECT NOT AT TOP LEVEL - effectful_expect_in_function_body.md:3:2:3:15
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Effectful Expect Not At Top Level")
		(region (start 3 2) (end 3 15))
		(headline
			(reflow "An ")
			(annotated code "expect!")
			(reflow " can only be written at the top level of a mod. Only ")
			(annotated code "roc test")
			(reflow " runs it, so it cannot be part of a function body. Use a plain ")
			(annotated code "expect")
			(reflow " here instead."))
		(document
			(source-region (file "effectful_expect_in_function_body.md") (start 3 2) (end 3 15) (annotation error) (line-text "\texpect! n > 0")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,OpFatArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwExpectBang,LowerIdent,OpGreaterThan,Int,
LowerIdent,OpPlus,Int,
CloseCurly,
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
				(e-block
					(statements
						(s-expect-effectful
							(e-binop (op ">")
								(e-ident (raw "n"))
								(e-int (raw "0"))))
						(e-binop (op "+")
							(e-ident (raw "n"))
							(e-int (raw "1")))))))))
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
			(e-block
				(s-expect-effectful
					(e-dispatch-call (method "is_gt") (constraint-fn-var 223)
						(receiver
							(e-lookup-local
								(p-assign (ident "n"))))
						(args
							(e-num (value "0")))))
				(e-dispatch-call (method "plus") (constraint-fn-var 226)
					(receiver
						(e-lookup-local
							(p-assign (ident "n"))))
					(args
						(e-num (value "1"))))))
		(annotation
			(ty-fn (effectful true)
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "U64 => U64")))
	(expressions
		(expr (type "U64 => U64"))))
~~~

# META
~~~ini
description=A use of a top-level constant whose type the infinite-type check rejects gets a copy of the cycle, which is reported once, at the constant
type=snippet
~~~
# SOURCE
~~~roc
d = Dict.empty().update(1.I64, |value| value.ok_or(0))

n = d.len()
~~~
# EXPECTED
TYPE MISMATCH - infinite_type_use_of_rejected_constant.md:1:52:1:53
INFINITE TYPE - infinite_type_use_of_rejected_constant.md:1:1:1:55
INFINITE TYPE - infinite_type_use_of_rejected_constant.md:3:5:3:6
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 1 52) (end 1 53))
		(headline
			(reflow "This number is being used where a non-number type is needed."))
		(document
			(source-region (file "infinite_type_use_of_rejected_constant.md") (start 1 52) (end 1 53) (annotation error) (line-text "d = Dict.empty().update(1.I64, |value| value.ok_or(0))"))
			(line-break)
			(reflow "Other code expects this to have the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "Try(_ok, [Missing])")
			(annotation-end)))
	(report
		(severity runtime_error)
		(title "Infinite Type")
		(region (start 1 1) (end 1 55))
		(headline
			(reflow "I am inferring a weird self-referential type."))
		(document
			(source-region (file "infinite_type_use_of_rejected_constant.md") (start 1 1) (end 1 55) (annotation error) (line-text "d = Dict.empty().update(1.I64, |value| value.ok_or(0))"))
			(line-break)
			(reflow "Here is my best effort at writing down the type. You will see")
			(reflow " ")
			(annotated code "<RecursiveType>")
			(reflow " ")
			(reflow "for parts of the type that repeat infinitely.")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "Try(<RecursiveType>, [Missing])")
			(annotation-end)
			(line-break)))
	(report
		(severity runtime_error)
		(title "Infinite Type")
		(region (start 3 5) (end 3 6))
		(headline
			(reflow "I am inferring a weird self-referential type."))
		(document
			(source-region (file "infinite_type_use_of_rejected_constant.md") (start 3 5) (end 3 6) (annotation error) (line-text "n = d.len()"))
			(line-break)
			(reflow "Here is my best effort at writing down the type. You will see")
			(reflow " ")
			(annotated code "<RecursiveType>")
			(reflow " ")
			(reflow "for parts of the type that repeat infinitely.")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "Try(<RecursiveType>, [Missing])")
			(annotation-end)
			(line-break))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,NoSpaceDotLowerIdent,NoSpaceOpenRound,Int,NoSpaceDotUpperIdent,Comma,OpBar,LowerIdent,OpBar,LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,Int,CloseRound,CloseRound,
LowerIdent,OpAssign,LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "d"))
			(e-method-call (method ".update")
				(receiver
					(e-apply
						(e-ident (raw "Dict.empty"))))
				(args
					(e-typed-int (raw "1") (type "I64"))
					(e-lambda
						(args
							(p-ident (raw "value")))
						(e-method-call (method ".ok_or")
							(receiver
								(e-ident (raw "value")))
							(args
								(e-int (raw "0"))))))))
		(s-decl
			(p-ident (raw "n"))
			(e-method-call (method ".len")
				(receiver
					(e-ident (raw "d")))
				(args)))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "d"))
		(e-dispatch-call (method "update") (constraint-fn-var 232)
			(receiver
				(e-call (constraint-fn-var 230)
					(e-lookup-external
						(builtin))))
			(args
				(e-typed-int (value "1") (type "I64"))
				(e-lambda
					(args
						(p-assign (ident "value")))
					(e-dispatch-call (method "ok_or") (constraint-fn-var 258)
						(receiver
							(e-lookup-local
								(p-assign (ident "value"))))
						(args
							(e-runtime-error (tag "erroneous_value_expr"))))))))
	(d-let
		(p-assign (ident "n"))
		(e-dispatch-call (method "len") (constraint-fn-var 284)
			(receiver
				(e-runtime-error (tag "erroneous_value_use")))
			(args))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Error"))
		(patt (type "U64")))
	(expressions
		(expr (type "Error"))
		(expr (type "U64"))))
~~~

# META
~~~ini
description=A cycle reported at a local binding inside a top-level constant's lambda also rejects the constant and every use of it, without reporting again
type=snippet
~~~
# SOURCE
~~~roc
d = Dict.empty().update(1.I64, |value| {
    before = value.ok_or(0)
    before + 1
})

n = d.len()
~~~
# EXPECTED
TYPE MISMATCH - infinite_type_local_binding_in_constant.md:2:26:2:27
INFINITE TYPE - infinite_type_local_binding_in_constant.md:2:5:2:11
INFINITE TYPE - infinite_type_local_binding_in_constant.md:6:5:6:6
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 2 26) (end 2 27))
		(headline
			(reflow "This number is being used where a non-number type is needed."))
		(document
			(source-region (file "infinite_type_local_binding_in_constant.md") (start 2 26) (end 2 27) (annotation error) (line-text "    before = value.ok_or(0)"))
			(line-break)
			(reflow "It gets that type from here:")
			(line-break)
			(source-region (file "infinite_type_local_binding_in_constant.md") (start 1 40) (end 4 2) (annotation error) (line-text "d = Dict.empty().update(1.I64, |value| {\n    before = value.ok_or(0)\n    before + 1\n})"))
			(line-break)
			(reflow "Other code expects this to have the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "Try(<RecursiveType>, [Missing])")
			(annotation-end)))
	(report
		(severity runtime_error)
		(title "Infinite Type")
		(region (start 2 5) (end 2 11))
		(headline
			(reflow "I am inferring a weird self-referential type."))
		(document
			(source-region (file "infinite_type_local_binding_in_constant.md") (start 2 5) (end 2 11) (annotation error) (line-text "    before = value.ok_or(0)"))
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
		(region (start 6 5) (end 6 6))
		(headline
			(reflow "I am inferring a weird self-referential type."))
		(document
			(source-region (file "infinite_type_local_binding_in_constant.md") (start 6 5) (end 6 6) (annotation error) (line-text "n = d.len()"))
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
LowerIdent,OpAssign,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,NoSpaceDotLowerIdent,NoSpaceOpenRound,Int,NoSpaceDotUpperIdent,Comma,OpBar,LowerIdent,OpBar,OpenCurly,
LowerIdent,OpAssign,LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,Int,CloseRound,
LowerIdent,OpPlus,Int,
CloseCurly,CloseRound,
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
						(e-block
							(statements
								(s-decl
									(p-ident (raw "before"))
									(e-method-call (method ".ok_or")
										(receiver
											(e-ident (raw "value")))
										(args
											(e-int (raw "0")))))
								(e-binop (op "+")
									(e-ident (raw "before"))
									(e-int (raw "1")))))))))
		(s-decl
			(p-ident (raw "n"))
			(e-method-call (method ".len")
				(receiver
					(e-ident (raw "d")))
				(args)))))
~~~
# FORMATTED
~~~roc
d = Dict.empty().update(
	1.I64,
	|value| {
		before = value.ok_or(0)
		before + 1
	},
)

n = d.len()
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "d"))
		(e-dispatch-call (method "update") (constraint-fn-var 239)
			(receiver
				(e-call (constraint-fn-var 237)
					(e-lookup-external
						(builtin))))
			(args
				(e-typed-int (value "1") (type "I64"))
				(e-lambda
					(args
						(p-assign (ident "value")))
					(e-block
						(s-runtime-error (tag "erroneous_value_expr"))
						(e-runtime-error (tag "erroneous_value_expr")
							(e-runtime-error (tag "erroneous_value_use"))
							(e-runtime-error (tag "erroneous_value_expr"))))))))
	(d-let
		(p-assign (ident "n"))
		(e-dispatch-call (method "len") (constraint-fn-var 293)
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

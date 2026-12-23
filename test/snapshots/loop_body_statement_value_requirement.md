# META
~~~ini
description=A loop body statement whose value a later requirement rejects retires the statement's expression, not the loop body
type=snippet
~~~
# SOURCE
~~~roc
f = |s| {
	g = |a| a + 0
	for _n in s {
		g(5)
	}
	{}
}
~~~
# EXPECTED
TYPE MISMATCH - loop_body_statement_value_requirement.md:4:3:4:4
MISSING METHOD - loop_body_statement_value_requirement.md:4:3:4:7
TYPE MISMATCH - loop_body_statement_value_requirement.md:4:5:4:6
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 4 3) (end 4 4))
		(headline
			(reflow "This use needs a number in the definition it uses to have a non-number type."))
		(document
			(source-region (file "loop_body_statement_value_requirement.md") (start 4 3) (end 4 4) (annotation error) (line-text "\t\tg(5)"))
			(line-break)
			(reflow "The number is here:")
			(line-break)
			(source-region (file "loop_body_statement_value_requirement.md") (start 2 14) (end 2 15) (annotation error) (line-text "\tg = |a| a + 0"))
			(line-break)
			(reflow "Other code expects this to have the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "{}")
			(annotation-end)))
	(report
		(severity runtime_error)
		(title "Missing Method")
		(region (start 4 3) (end 4 7))
		(headline
			(reflow "This use needs the")
			(reflow " ")
			(annotated code "plus")
			(reflow " ")
			(reflow "method, but the type being used doesn't have that method."))
		(document
			(source-region (file "loop_body_statement_value_requirement.md") (start 4 3) (end 4 7) (annotation error) (line-text "\t\tg(5)"))
			(line-break)
			(reflow "The value's type, which does not have a method named ")
			(annotated code "plus")
			(reflow ",")
			(reflow " ")
			(reflow "is:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "{}")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "This use needs that because of this code in the definition it uses:")
			(line-break)
			(source-region (file "loop_body_statement_value_requirement.md") (start 2 10) (end 2 15) (annotation error) (line-text "\tg = |a| a + 0"))))
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 4 5) (end 4 6))
		(headline
			(reflow "This number is being used where a non-number type is needed."))
		(document
			(source-region (file "loop_body_statement_value_requirement.md") (start 4 5) (end 4 6) (annotation error) (line-text "\t\tg(5)"))
			(line-break)
			(reflow "It gets that type from here:")
			(line-break)
			(source-region (file "loop_body_statement_value_requirement.md") (start 4 3) (end 4 7) (annotation error) (line-text "\t\tg(5)"))
			(line-break)
			(reflow "Other code expects this to have the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "{}")
			(annotation-end))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,OpPlus,Int,
KwFor,NamedUnderscore,KwIn,LowerIdent,OpenCurly,
LowerIdent,NoSpaceOpenRound,Int,CloseRound,
CloseCurly,
OpenCurly,CloseCurly,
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
					(p-ident (raw "s")))
				(e-block
					(statements
						(s-decl
							(p-ident (raw "g"))
							(e-lambda
								(args
									(p-ident (raw "a")))
								(e-binop (op "+")
									(e-ident (raw "a"))
									(e-int (raw "0")))))
						(s-for
							(p-ident (raw "_n"))
							(e-ident (raw "s"))
							(e-block
								(statements
									(e-apply
										(e-ident (raw "g"))
										(e-int (raw "5"))))))
						(e-record)))))))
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
				(p-assign (ident "s")))
			(e-block
				(s-let
					(p-assign (ident "g"))
					(e-lambda
						(args
							(p-assign (ident "a")))
						(e-dispatch-call (method "plus") (constraint-fn-var 227)
							(receiver
								(e-lookup-local
									(p-assign (ident "a"))))
							(args
								(e-num (value "0"))))))
				(s-for
					(p-assign (ident "_n"))
					(e-lookup-local
						(p-assign (ident "s")))
					(e-block
						(s-expr
							(e-runtime-error (tag "erroneous_value_expr")))
						(e-empty_record)))
				(e-empty_record)))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "b -> {} where [b.iter : b -> Iter(_item)]")))
	(expressions
		(expr (type "b -> {} where [b.iter : b -> Iter(_item)]"))))
~~~

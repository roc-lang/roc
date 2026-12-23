# META
~~~ini
description=A destructured value a later requirement rejects retires that value, not the loop body or function body around it
type=snippet
~~~
# SOURCE
~~~roc
f = |s| {
	g = |a| a + 0
	for _n in s {
		{} = g(5)
	}
	{}
}

h = |_x| {
	g = |a| a + 0
	{} = g(5)
	{}
}
~~~
# EXPECTED
TYPE MISMATCH - statement_destructure_requirement.md:4:8:4:9
MISSING METHOD - statement_destructure_requirement.md:4:8:4:12
TYPE MISMATCH - statement_destructure_requirement.md:4:10:4:11
TYPE MISMATCH - statement_destructure_requirement.md:11:7:11:8
MISSING METHOD - statement_destructure_requirement.md:11:7:11:11
TYPE MISMATCH - statement_destructure_requirement.md:11:9:11:10
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 4 8) (end 4 9))
		(headline
			(reflow "This use needs a number in the definition it uses to have a non-number type."))
		(document
			(source-region (file "statement_destructure_requirement.md") (start 4 8) (end 4 9) (annotation error) (line-text "\t\t{} = g(5)"))
			(line-break)
			(reflow "The number is here:")
			(line-break)
			(source-region (file "statement_destructure_requirement.md") (start 2 14) (end 2 15) (annotation error) (line-text "\tg = |a| a + 0"))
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
		(region (start 4 8) (end 4 12))
		(headline
			(reflow "This use needs the")
			(reflow " ")
			(annotated code "plus")
			(reflow " ")
			(reflow "method, but the type being used doesn't have that method."))
		(document
			(source-region (file "statement_destructure_requirement.md") (start 4 8) (end 4 12) (annotation error) (line-text "\t\t{} = g(5)"))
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
			(source-region (file "statement_destructure_requirement.md") (start 2 10) (end 2 15) (annotation error) (line-text "\tg = |a| a + 0"))))
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 4 10) (end 4 11))
		(headline
			(reflow "This number is being used where a non-number type is needed."))
		(document
			(source-region (file "statement_destructure_requirement.md") (start 4 10) (end 4 11) (annotation error) (line-text "\t\t{} = g(5)"))
			(line-break)
			(reflow "It gets that type from here:")
			(line-break)
			(source-region (file "statement_destructure_requirement.md") (start 4 8) (end 4 12) (annotation error) (line-text "\t\t{} = g(5)"))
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
		(title "Type Mismatch")
		(region (start 11 7) (end 11 8))
		(headline
			(reflow "This use needs a number in the definition it uses to have a non-number type."))
		(document
			(source-region (file "statement_destructure_requirement.md") (start 11 7) (end 11 8) (annotation error) (line-text "\t{} = g(5)"))
			(line-break)
			(reflow "The number is here:")
			(line-break)
			(source-region (file "statement_destructure_requirement.md") (start 10 14) (end 10 15) (annotation error) (line-text "\tg = |a| a + 0"))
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
		(region (start 11 7) (end 11 11))
		(headline
			(reflow "This use needs the")
			(reflow " ")
			(annotated code "plus")
			(reflow " ")
			(reflow "method, but the type being used doesn't have that method."))
		(document
			(source-region (file "statement_destructure_requirement.md") (start 11 7) (end 11 11) (annotation error) (line-text "\t{} = g(5)"))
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
			(source-region (file "statement_destructure_requirement.md") (start 10 10) (end 10 15) (annotation error) (line-text "\tg = |a| a + 0"))))
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 11 9) (end 11 10))
		(headline
			(reflow "This number is being used where a non-number type is needed."))
		(document
			(source-region (file "statement_destructure_requirement.md") (start 11 9) (end 11 10) (annotation error) (line-text "\t{} = g(5)"))
			(line-break)
			(reflow "It gets that type from here:")
			(line-break)
			(source-region (file "statement_destructure_requirement.md") (start 11 7) (end 11 11) (annotation error) (line-text "\t{} = g(5)"))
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
OpenCurly,CloseCurly,OpAssign,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
CloseCurly,
OpenCurly,CloseCurly,
CloseCurly,
LowerIdent,OpAssign,OpBar,NamedUnderscore,OpBar,OpenCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,OpPlus,Int,
OpenCurly,CloseCurly,OpAssign,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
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
									(s-decl
										(p-record)
										(e-apply
											(e-ident (raw "g"))
											(e-int (raw "5")))))))
						(e-record)))))
		(s-decl
			(p-ident (raw "h"))
			(e-lambda
				(args
					(p-ident (raw "_x")))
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
						(s-decl
							(p-record)
							(e-apply
								(e-ident (raw "g"))
								(e-int (raw "5"))))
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
						(e-dispatch-call (method "plus") (constraint-fn-var 246)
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
						(s-let
							(p-record-destructure
								(destructs))
							(e-runtime-error (tag "erroneous_value_expr")))
						(e-empty_record)))
				(e-empty_record))))
	(d-let
		(p-assign (ident "h"))
		(e-lambda
			(args
				(p-assign (ident "_x")))
			(e-block
				(s-let
					(p-assign (ident "g"))
					(e-lambda
						(args
							(p-assign (ident "a")))
						(e-dispatch-call (method "plus") (constraint-fn-var 290)
							(receiver
								(e-lookup-local
									(p-assign (ident "a"))))
							(args
								(e-num (value "0"))))))
				(s-let
					(p-record-destructure
						(destructs))
					(e-runtime-error (tag "erroneous_value_expr")))
				(e-empty_record)))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "b -> {} where [b.iter : b -> Iter(_item)]"))
		(patt (type "_arg -> {}")))
	(expressions
		(expr (type "b -> {} where [b.iter : b -> Iter(_item)]"))
		(expr (type "_arg -> {}"))))
~~~

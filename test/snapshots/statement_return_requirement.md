# META
~~~ini
description=A returned value a later requirement rejects retires that value, not the loop body, function body, or function around it, annotated or not
type=snippet
~~~
# SOURCE
~~~roc
f : List(U8) -> {}
f = |s| {
	g = |a| a + 0
	for _n in s {
		return g(5)
	}
	{}
}

h : U8 -> {}
h = |_x| {
	g = |a| a + 0
	return g(5)
	{}
}

i = |s| {
	g = |a| a + 0
	for _n in s {
		return g(5)
	}
	{}
}

j = |x| {
	g = |a| a + 0
	if x == 0 {
		return g(5)
	}
	{}
}
~~~
# EXPECTED
UNREACHABLE CODE - statement_return_requirement.md:14:2:14:4
TYPE MISMATCH - statement_return_requirement.md:5:10:5:11
MISSING METHOD - statement_return_requirement.md:5:10:5:14
TYPE MISMATCH - statement_return_requirement.md:5:12:5:13
TYPE MISMATCH - statement_return_requirement.md:13:9:13:10
MISSING METHOD - statement_return_requirement.md:13:9:13:13
TYPE MISMATCH - statement_return_requirement.md:13:11:13:12
TYPE MISMATCH - statement_return_requirement.md:20:10:20:11
MISSING METHOD - statement_return_requirement.md:20:10:20:14
TYPE MISMATCH - statement_return_requirement.md:20:12:20:13
TYPE MISMATCH - statement_return_requirement.md:28:10:28:11
MISSING METHOD - statement_return_requirement.md:28:10:28:14
TYPE MISMATCH - statement_return_requirement.md:28:12:28:13
# PROBLEMS
~~~clojure
(reports
	(report
		(severity warning)
		(title "Unreachable Code")
		(region (start 14 2) (end 14 4))
		(headline
			(reflow "This code will never run, because the code before it always ends with a ")
			(annotated code "return")
			(reflow ", ")
			(annotated code "crash")
			(reflow ", or ")
			(annotated code "break")
			(reflow ", or loops forever."))
		(document
			(source-region (file "statement_return_requirement.md") (start 14 2) (end 14 4) (annotation error) (line-text "\t{}"))
			(reflow "Remove this code, or change the code before it so that it can finish.")))
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 5 10) (end 5 11))
		(headline
			(reflow "This use needs a number in the definition it uses to have a non-number type."))
		(document
			(source-region (file "statement_return_requirement.md") (start 5 10) (end 5 11) (annotation error) (line-text "\t\treturn g(5)"))
			(line-break)
			(reflow "The number is here:")
			(line-break)
			(source-region (file "statement_return_requirement.md") (start 3 14) (end 3 15) (annotation error) (line-text "\tg = |a| a + 0"))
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
		(region (start 5 10) (end 5 14))
		(headline
			(reflow "This use needs the")
			(reflow " ")
			(annotated code "plus")
			(reflow " ")
			(reflow "method, but the type being used doesn't have that method."))
		(document
			(source-region (file "statement_return_requirement.md") (start 5 10) (end 5 14) (annotation error) (line-text "\t\treturn g(5)"))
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
			(source-region (file "statement_return_requirement.md") (start 3 10) (end 3 15) (annotation error) (line-text "\tg = |a| a + 0"))))
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 5 12) (end 5 13))
		(headline
			(reflow "This number is being used where a non-number type is needed."))
		(document
			(source-region (file "statement_return_requirement.md") (start 5 12) (end 5 13) (annotation error) (line-text "\t\treturn g(5)"))
			(line-break)
			(reflow "It gets that type from here:")
			(line-break)
			(source-region (file "statement_return_requirement.md") (start 5 10) (end 5 14) (annotation error) (line-text "\t\treturn g(5)"))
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
		(region (start 13 9) (end 13 10))
		(headline
			(reflow "This use needs a number in the definition it uses to have a non-number type."))
		(document
			(source-region (file "statement_return_requirement.md") (start 13 9) (end 13 10) (annotation error) (line-text "\treturn g(5)"))
			(line-break)
			(reflow "The number is here:")
			(line-break)
			(source-region (file "statement_return_requirement.md") (start 12 14) (end 12 15) (annotation error) (line-text "\tg = |a| a + 0"))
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
		(region (start 13 9) (end 13 13))
		(headline
			(reflow "This use needs the")
			(reflow " ")
			(annotated code "plus")
			(reflow " ")
			(reflow "method, but the type being used doesn't have that method."))
		(document
			(source-region (file "statement_return_requirement.md") (start 13 9) (end 13 13) (annotation error) (line-text "\treturn g(5)"))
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
			(source-region (file "statement_return_requirement.md") (start 12 10) (end 12 15) (annotation error) (line-text "\tg = |a| a + 0"))))
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 13 11) (end 13 12))
		(headline
			(reflow "This number is being used where a non-number type is needed."))
		(document
			(source-region (file "statement_return_requirement.md") (start 13 11) (end 13 12) (annotation error) (line-text "\treturn g(5)"))
			(line-break)
			(reflow "It gets that type from here:")
			(line-break)
			(source-region (file "statement_return_requirement.md") (start 13 9) (end 13 13) (annotation error) (line-text "\treturn g(5)"))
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
		(region (start 20 10) (end 20 11))
		(headline
			(reflow "This use needs a number in the definition it uses to have a non-number type."))
		(document
			(source-region (file "statement_return_requirement.md") (start 20 10) (end 20 11) (annotation error) (line-text "\t\treturn g(5)"))
			(line-break)
			(reflow "The number is here:")
			(line-break)
			(source-region (file "statement_return_requirement.md") (start 18 14) (end 18 15) (annotation error) (line-text "\tg = |a| a + 0"))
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
		(region (start 20 10) (end 20 14))
		(headline
			(reflow "This use needs the")
			(reflow " ")
			(annotated code "plus")
			(reflow " ")
			(reflow "method, but the type being used doesn't have that method."))
		(document
			(source-region (file "statement_return_requirement.md") (start 20 10) (end 20 14) (annotation error) (line-text "\t\treturn g(5)"))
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
			(source-region (file "statement_return_requirement.md") (start 18 10) (end 18 15) (annotation error) (line-text "\tg = |a| a + 0"))))
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 20 12) (end 20 13))
		(headline
			(reflow "This number is being used where a non-number type is needed."))
		(document
			(source-region (file "statement_return_requirement.md") (start 20 12) (end 20 13) (annotation error) (line-text "\t\treturn g(5)"))
			(line-break)
			(reflow "It gets that type from here:")
			(line-break)
			(source-region (file "statement_return_requirement.md") (start 20 10) (end 20 14) (annotation error) (line-text "\t\treturn g(5)"))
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
		(region (start 28 10) (end 28 11))
		(headline
			(reflow "This use needs a number in the definition it uses to have a non-number type."))
		(document
			(source-region (file "statement_return_requirement.md") (start 28 10) (end 28 11) (annotation error) (line-text "\t\treturn g(5)"))
			(line-break)
			(reflow "The number is here:")
			(line-break)
			(source-region (file "statement_return_requirement.md") (start 26 14) (end 26 15) (annotation error) (line-text "\tg = |a| a + 0"))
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
		(region (start 28 10) (end 28 14))
		(headline
			(reflow "This use needs the")
			(reflow " ")
			(annotated code "plus")
			(reflow " ")
			(reflow "method, but the type being used doesn't have that method."))
		(document
			(source-region (file "statement_return_requirement.md") (start 28 10) (end 28 14) (annotation error) (line-text "\t\treturn g(5)"))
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
			(source-region (file "statement_return_requirement.md") (start 26 10) (end 26 15) (annotation error) (line-text "\tg = |a| a + 0"))))
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 28 12) (end 28 13))
		(headline
			(reflow "This number is being used where a non-number type is needed."))
		(document
			(source-region (file "statement_return_requirement.md") (start 28 12) (end 28 13) (annotation error) (line-text "\t\treturn g(5)"))
			(line-break)
			(reflow "It gets that type from here:")
			(line-break)
			(source-region (file "statement_return_requirement.md") (start 28 10) (end 28 14) (annotation error) (line-text "\t\treturn g(5)"))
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
LowerIdent,OpColon,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,OpArrow,OpenCurly,CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,OpPlus,Int,
KwFor,NamedUnderscore,KwIn,LowerIdent,OpenCurly,
KwReturn,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
CloseCurly,
OpenCurly,CloseCurly,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,OpenCurly,CloseCurly,
LowerIdent,OpAssign,OpBar,NamedUnderscore,OpBar,OpenCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,OpPlus,Int,
KwReturn,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
OpenCurly,CloseCurly,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,OpPlus,Int,
KwFor,NamedUnderscore,KwIn,LowerIdent,OpenCurly,
KwReturn,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
CloseCurly,
OpenCurly,CloseCurly,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,OpPlus,Int,
KwIf,LowerIdent,OpEquals,Int,OpenCurly,
KwReturn,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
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
		(s-type-anno (name "f")
			(ty-fn
				(ty-apply
					(ty (name "List"))
					(ty (name "U8")))
				(ty-record)))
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
									(s-return
										(e-apply
											(e-ident (raw "g"))
											(e-int (raw "5")))))))
						(e-record)))))
		(s-type-anno (name "h")
			(ty-fn
				(ty (name "U8"))
				(ty-record)))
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
						(s-return
							(e-apply
								(e-ident (raw "g"))
								(e-int (raw "5"))))
						(e-record)))))
		(s-decl
			(p-ident (raw "i"))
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
									(s-return
										(e-apply
											(e-ident (raw "g"))
											(e-int (raw "5")))))))
						(e-record)))))
		(s-decl
			(p-ident (raw "j"))
			(e-lambda
				(args
					(p-ident (raw "x")))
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
						(e-if-without-else
							(e-binop (op "==")
								(e-ident (raw "x"))
								(e-int (raw "0")))
							(e-block
								(statements
									(s-return
										(e-apply
											(e-ident (raw "g"))
											(e-int (raw "5")))))))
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
						(e-dispatch-call (method "plus") (constraint-fn-var 304)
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
						(s-return
							(e-runtime-error (tag "erroneous_value_expr")))
						(e-empty_record)))
				(e-empty_record)))
		(annotation
			(ty-fn (effectful false)
				(ty-apply (name "List") (builtin)
					(ty-lookup (name "U8") (builtin)))
				(ty-record))))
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
						(e-dispatch-call (method "plus") (constraint-fn-var 353)
							(receiver
								(e-lookup-local
									(p-assign (ident "a"))))
							(args
								(e-num (value "0"))))))
				(s-return
					(e-runtime-error (tag "erroneous_value_expr")))
				(e-empty_record)))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "U8") (builtin))
				(ty-record))))
	(d-let
		(p-assign (ident "i"))
		(e-lambda
			(args
				(p-assign (ident "s")))
			(e-block
				(s-let
					(p-assign (ident "g"))
					(e-lambda
						(args
							(p-assign (ident "a")))
						(e-dispatch-call (method "plus") (constraint-fn-var 374)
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
						(s-return
							(e-runtime-error (tag "erroneous_value_expr")))
						(e-empty_record)))
				(e-empty_record))))
	(d-let
		(p-assign (ident "j"))
		(e-lambda
			(args
				(p-assign (ident "x")))
			(e-block
				(s-let
					(p-assign (ident "g"))
					(e-lambda
						(args
							(p-assign (ident "a")))
						(e-dispatch-call (method "plus") (constraint-fn-var 406)
							(receiver
								(e-lookup-local
									(p-assign (ident "a"))))
							(args
								(e-num (value "0"))))))
				(s-expr
					(e-if
						(if-branches
							(if-branch
								(e-method-eq (negated "false")
									(lhs
										(e-lookup-local
											(p-assign (ident "x"))))
									(rhs
										(e-num (value "0"))))
								(e-block
									(e-return
										(e-runtime-error (tag "erroneous_value_expr"))))))
						(if-else
							(e-empty_record))))
				(e-empty_record)))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "List(U8) -> {}"))
		(patt (type "U8 -> {}"))
		(patt (type "b -> {} where [b.iter : b -> Iter(_item)]"))
		(patt (type "b -> {} where [b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)]), b.is_eq : b, b -> Bool]")))
	(expressions
		(expr (type "List(U8) -> {}"))
		(expr (type "U8 -> {}"))
		(expr (type "b -> {} where [b.iter : b -> Iter(_item)]"))
		(expr (type "b -> {} where [b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)]), b.is_eq : b, b -> Bool]"))))
~~~

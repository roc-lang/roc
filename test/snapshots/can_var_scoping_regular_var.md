# META
~~~ini
description=Variable scoping with var keyword
type=snippet
~~~
# SOURCE
~~~roc
# Regular function with var usage
processItems = |items| {
	var count_ = 0
	var total_ = 0

	# Reassign vars within same function - should work
	count_ = count_ + 1
	total_ = total_ + 10

	# Nested function - var reassignment should fail across function boundary
	nestedFunc = |_| {
		count_ = count_ + 5 # Should cause error - different function
		total_ = total_ * 2 # Should cause error - different function
		count_
	}

	result = nestedFunc({})
	total_ + result
}
~~~
# EXPECTED
VAR NAME MISSING `$` - can_var_scoping_regular_var.md:3:6:3:12
VAR NAME MISSING `$` - can_var_scoping_regular_var.md:4:6:4:12
VAR REASSIGNMENT ERROR - can_var_scoping_regular_var.md:12:3:12:9
VAR REASSIGNMENT ERROR - can_var_scoping_regular_var.md:13:3:13:9
CLOSING OVER A VAR - can_var_scoping_regular_var.md:14:3:14:9
UNUSED VARIABLE - can_var_scoping_regular_var.md:2:17:2:22
# PROBLEMS
~~~clojure
(reports
	(report
		(severity warning)
		(title "Var Name Missing `$`")
		(region (start 3 6) (end 3 12))
		(headline
			(reflow "The mutable binding ")
			(annotated symbol-unqualified "count_")
			(reflow " is declared with ")
			(annotated keyword "var")
			(reflow " but its name does not start with ")
			(annotated code "$")
			(reflow "."))
		(document
			(reflow "Rename this binding and all of its uses to ")
			(annotated symbol-unqualified "$count_")
			(reflow ". The name is only a convention; mutability comes from the ")
			(annotated keyword "var")
			(reflow " declaration.")
			(line-break)
			(line-break)
			(source-region (file "can_var_scoping_regular_var.md") (start 3 6) (end 3 12) (annotation warning) (line-text "\tvar count_ = 0"))))
	(report
		(severity warning)
		(title "Var Name Missing `$`")
		(region (start 4 6) (end 4 12))
		(headline
			(reflow "The mutable binding ")
			(annotated symbol-unqualified "total_")
			(reflow " is declared with ")
			(annotated keyword "var")
			(reflow " but its name does not start with ")
			(annotated code "$")
			(reflow "."))
		(document
			(reflow "Rename this binding and all of its uses to ")
			(annotated symbol-unqualified "$total_")
			(reflow ". The name is only a convention; mutability comes from the ")
			(annotated keyword "var")
			(reflow " declaration.")
			(line-break)
			(line-break)
			(source-region (file "can_var_scoping_regular_var.md") (start 4 6) (end 4 12) (annotation warning) (line-text "\tvar total_ = 0"))))
	(report
		(severity runtime_error)
		(title "Var Reassignment Error")
		(region (start 12 3) (end 12 9))
		(headline
			(reflow "Cannot reassign a ")
			(annotated keyword "var")
			(reflow " from outside the function where it was declared."))
		(document
			(source-region (file "can_var_scoping_regular_var.md") (start 12 3) (end 12 9) (annotation error) (line-text "\t\tcount_ = count_ + 5 # Should cause error - different function"))
			(line-break)
			(reflow "Variables declared with ")
			(annotated keyword "var")
			(reflow " can only be reassigned within the same function scope.")))
	(report
		(severity runtime_error)
		(title "Var Reassignment Error")
		(region (start 13 3) (end 13 9))
		(headline
			(reflow "Cannot reassign a ")
			(annotated keyword "var")
			(reflow " from outside the function where it was declared."))
		(document
			(source-region (file "can_var_scoping_regular_var.md") (start 13 3) (end 13 9) (annotation error) (line-text "\t\ttotal_ = total_ * 2 # Should cause error - different function"))
			(line-break)
			(reflow "Variables declared with ")
			(annotated keyword "var")
			(reflow " can only be reassigned within the same function scope.")))
	(report
		(severity runtime_error)
		(title "Closing Over A Var")
		(region (start 14 3) (end 14 9))
		(headline
			(reflow "This function can't use ")
			(annotated symbol-unqualified "count_")
			(reflow ", because it is a ")
			(annotated keyword "var")
			(reflow " declared outside the function."))
		(document
			(source-region (file "can_var_scoping_regular_var.md") (start 14 3) (end 14 9) (annotation error) (line-text "\t\tcount_"))
			(line-break)
			(reflow "Functions can't close over a ")
			(annotated keyword "var")
			(reflow ", because it might be reassigned after the function is defined. Instead, you can assign its value to a constant outside the function, and use that constant inside the function:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "current_count_ = count_")
			(annotation-end)))
	(report
		(severity warning)
		(title "Unused Variable")
		(region (start 2 17) (end 2 22))
		(headline
			(reflow "Variable ")
			(annotated symbol-unqualified "items")
			(reflow " is defined here and then never used."))
		(document
			(reflow "If this variable is intentionally unused, rename it to ")
			(annotated symbol-unqualified "_items")
			(reflow ".")
			(line-break)
			(source-region (file "can_var_scoping_regular_var.md") (start 2 17) (end 2 22) (annotation error) (line-text "processItems = |items| {")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,Int,
KwVar,LowerIdent,OpAssign,Int,
LowerIdent,OpAssign,LowerIdent,OpPlus,Int,
LowerIdent,OpAssign,LowerIdent,OpPlus,Int,
LowerIdent,OpAssign,OpBar,Underscore,OpBar,OpenCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,Int,
LowerIdent,OpAssign,LowerIdent,OpStar,Int,
LowerIdent,
CloseCurly,
LowerIdent,OpAssign,LowerIdent,NoSpaceOpenRound,OpenCurly,CloseCurly,CloseRound,
LowerIdent,OpPlus,LowerIdent,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "processItems"))
			(e-lambda
				(args
					(p-ident (raw "items")))
				(e-block
					(statements
						(s-var (name "count_")
							(e-int (raw "0")))
						(s-var (name "total_")
							(e-int (raw "0")))
						(s-decl
							(p-ident (raw "count_"))
							(e-binop (op "+")
								(e-ident (raw "count_"))
								(e-int (raw "1"))))
						(s-decl
							(p-ident (raw "total_"))
							(e-binop (op "+")
								(e-ident (raw "total_"))
								(e-int (raw "10"))))
						(s-decl
							(p-ident (raw "nestedFunc"))
							(e-lambda
								(args
									(p-underscore))
								(e-block
									(statements
										(s-decl
											(p-ident (raw "count_"))
											(e-binop (op "+")
												(e-ident (raw "count_"))
												(e-int (raw "5"))))
										(s-decl
											(p-ident (raw "total_"))
											(e-binop (op "*")
												(e-ident (raw "total_"))
												(e-int (raw "2"))))
										(e-ident (raw "count_"))))))
						(s-decl
							(p-ident (raw "result"))
							(e-apply
								(e-ident (raw "nestedFunc"))
								(e-record)))
						(e-binop (op "+")
							(e-ident (raw "total_"))
							(e-ident (raw "result")))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "processItems"))
		(e-lambda
			(args
				(p-assign (ident "items")))
			(e-block
				(s-var
					(p-var-assign (ident "count_"))
					(e-num (value "0")))
				(s-var
					(p-var-assign (ident "total_"))
					(e-num (value "0")))
				(s-reassign
					(p-var-assign (ident "count_"))
					(e-dispatch-call (method "plus") (constraint-fn-var 248)
						(receiver
							(e-lookup-local
								(p-var-assign (ident "count_"))))
						(args
							(e-num (value "1")))))
				(s-reassign
					(p-var-assign (ident "total_"))
					(e-dispatch-call (method "plus") (constraint-fn-var 249)
						(receiver
							(e-lookup-local
								(p-var-assign (ident "total_"))))
						(args
							(e-num (value "10")))))
				(s-let
					(p-assign (ident "nestedFunc"))
					(e-lambda
						(args
							(p-underscore))
						(e-block
							(s-runtime-error (tag "var_across_function_boundary"))
							(s-runtime-error (tag "var_across_function_boundary"))
							(e-runtime-error (tag "var_captured_by_function")))))
				(s-let
					(p-assign (ident "result"))
					(e-call (constraint-fn-var 253)
						(e-lookup-local
							(p-assign (ident "nestedFunc")))
						(e-empty_record)))
				(e-dispatch-call (method "plus") (constraint-fn-var 254)
					(receiver
						(e-lookup-local
							(p-var-assign (ident "total_"))))
					(args
						(e-lookup-local
							(p-assign (ident "result")))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "_arg -> a where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]), a.plus : a, a -> a]")))
	(expressions
		(expr (type "_arg -> a where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]), a.plus : a, a -> a]"))))
~~~

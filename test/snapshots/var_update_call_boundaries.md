# META
~~~ini
description=A var update call is an ordinary var reassignment: it cannot update a var from outside the enclosing function or from inside an expect, but can update a var the expect declares
type=snippet
~~~
# SOURCE
~~~roc
f : List(U64) -> List(U64)
f = |items| {
	var $list = items
	add = |item| $list->append(item)
	expect {
		$list->append(1)
		True
	}
	expect {
		var $inner = [1.U64]
		$inner->append(2)
		$inner == [1, 2]
	}
	_ = add
	$list
}
~~~
# EXPECTED
VAR REASSIGNMENT ERROR - var_update_call_boundaries.md:4:15:4:20
VAR REASSIGNED IN EXPECT - var_update_call_boundaries.md:6:3:6:8
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Closing Over A Var")
		(region (start 4 15) (end 4 20))
		(headline
			(reflow "This function can't use ")
			(annotated symbol-unqualified "$list")
			(reflow ", because it is a ")
			(annotated keyword "var")
			(reflow " declared outside the function."))
		(document
			(source-region (file "var_update_call_boundaries.md") (start 4 15) (end 4 20) (annotation error) (line-text "\tadd = |item| $list->append(item)"))
			(line-break)
			(reflow "Functions can't close over a ")
			(annotated keyword "var")
			(reflow ", because it might be reassigned after the function is defined. Instead, you can assign its value to a constant outside the function, and use that constant inside the function:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "list = $list")
			(annotation-end)))
	(report
		(severity runtime_error)
		(title "Var Reassignment Error")
		(region (start 4 15) (end 4 20))
		(headline
			(reflow "Cannot reassign a ")
			(annotated keyword "var")
			(reflow " from outside the function where it was declared."))
		(document
			(source-region (file "var_update_call_boundaries.md") (start 4 15) (end 4 20) (annotation error) (line-text "\tadd = |item| $list->append(item)"))
			(line-break)
			(reflow "Variables declared with ")
			(annotated keyword "var")
			(reflow " can only be reassigned within the same function scope.")))
	(report
		(severity runtime_error)
		(title "Var Reassigned In Expect")
		(region (start 6 3) (end 6 8))
		(headline
			(reflow "This ")
			(annotated code "expect")
			(reflow " reassigns ")
			(annotated symbol-unqualified "$list")
			(reflow ", which was declared outside of it."))
		(document
			(source-region (file "var_update_call_boundaries.md") (start 6 3) (end 6 8) (annotation error) (line-text "\t\t$list->append(1)"))
			(line-break)
			(annotated symbol-unqualified "$list")
			(reflow " was declared in ")
			(source-location
				(file "var_update_call_boundaries.md")
				(line 3)
				(column 6))
			(reflow ".")
			(line-break)
			(source-region (file "var_update_call_boundaries.md") (start 3 6) (end 3 11) (annotation dim) (line-text "\tvar $list = items"))
			(line-break)
			(reflow "Optimized builds remove inline ")
			(annotated code "expect")
			(reflow "s, so an ")
			(annotated code "expect")
			(reflow " must not change variables declared outside of it, or the program would behave differently in optimized builds. Variables declared inside the ")
			(annotated code "expect")
			(reflow " can be reassigned freely."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,OpArrow,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,LowerIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,
KwExpect,OpenCurly,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
UpperIdent,
CloseCurly,
KwExpect,OpenCurly,
KwVar,LowerIdent,OpAssign,OpenSquare,Int,NoSpaceDotUpperIdent,CloseSquare,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
LowerIdent,OpEquals,OpenSquare,Int,Comma,Int,CloseSquare,
CloseCurly,
Underscore,OpAssign,LowerIdent,
LowerIdent,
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
					(ty (name "U64")))
				(ty-apply
					(ty (name "List"))
					(ty (name "U64")))))
		(s-decl
			(p-ident (raw "f"))
			(e-lambda
				(args
					(p-ident (raw "items")))
				(e-block
					(statements
						(s-var (name "$list")
							(e-ident (raw "items")))
						(s-decl
							(p-ident (raw "add"))
							(e-lambda
								(args
									(p-ident (raw "item")))
								(e-var-update-call (method "append")
									(target
										(e-ident (raw "$list")))
									(args
										(e-ident (raw "item"))))))
						(s-expect
							(e-block
								(statements
									(e-var-update-call (method "append")
										(target
											(e-ident (raw "$list")))
										(args
											(e-int (raw "1"))))
									(e-tag (raw "True")))))
						(s-expect
							(e-block
								(statements
									(s-var (name "$inner")
										(e-list
											(e-typed-int (raw "1") (type "U64"))))
									(e-var-update-call (method "append")
										(target
											(e-ident (raw "$inner")))
										(args
											(e-int (raw "2"))))
									(e-binop (op "==")
										(e-ident (raw "$inner"))
										(e-list
											(e-int (raw "1"))
											(e-int (raw "2")))))))
						(s-decl
							(p-underscore)
							(e-ident (raw "add")))
						(e-ident (raw "$list"))))))))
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
				(p-assign (ident "items")))
			(e-block
				(s-var
					(p-var-assign (ident "$list"))
					(e-lookup-local
						(p-assign (ident "items"))))
				(s-let
					(p-assign (ident "add"))
					(e-lambda
						(args
							(p-assign (ident "item")))
						(e-runtime-error (tag "var_across_function_boundary"))))
				(s-expect
					(e-block
						(s-runtime-error (tag "var_reassigned_in_expect"))
						(e-tag (name "True"))))
				(s-expect
					(e-block
						(s-var
							(p-var-assign (ident "$inner"))
							(e-list
								(elems
									(e-typed-int (value "1") (type "U64")))))
						(s-reassign (form "var-update-statement")
							(p-var-assign (ident "$inner"))
							(e-dispatch-call (method "append") (constraint-fn-var 259)
								(receiver
									(e-lookup-local
										(p-var-assign (ident "$inner"))))
								(args
									(e-num (value "2")))))
						(e-method-eq (negated "false")
							(lhs
								(e-lookup-local
									(p-var-assign (ident "$inner"))))
							(rhs
								(e-list
									(elems
										(e-num (value "1"))
										(e-num (value "2"))))))))
				(s-let
					(p-underscore)
					(e-lookup-local
						(p-assign (ident "add"))))
				(e-lookup-local
					(p-var-assign (ident "$list")))))
		(annotation
			(ty-fn (effectful false)
				(ty-apply (name "List") (builtin)
					(ty-lookup (name "U64") (builtin)))
				(ty-apply (name "List") (builtin)
					(ty-lookup (name "U64") (builtin)))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "List(U64) -> List(U64)")))
	(expressions
		(expr (type "List(U64) -> List(U64)"))))
~~~

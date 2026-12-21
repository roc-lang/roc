# META
~~~ini
description=static dispatch with num_literal is checked as expected
type=snippet
~~~
# SOURCE
~~~roc
call : a, (a -> b) -> b
call = |thing, f| { f(thing) }

y = 5 |> call(|i| {i + 1})

main = "${y}"
~~~
# EXPECTED
INVALID VAR UPDATE TARGET - issue_9075.md:4:5:4:6
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Invalid Var Update Target")
		(region (start 4 5) (end 4 6))
		(headline
			(reflow "The left side of ")
			(annotated code "->")
			(reflow " must be a ")
			(annotated keyword "var")
			(reflow " binding."))
		(document
			(source-region (file "issue_9075.md") (start 4 5) (end 4 6) (annotation error) (line-text "y = 5 |> call(|i| {i + 1})"))
			(line-break)
			(reflow "A var update call, like ")
			(annotated code "$items->append(item)")
			(reflow ", calls a method on a ")
			(annotated keyword "var")
			(reflow " binding and stores the result back into that binding. To pass a value to a function, use ")
			(annotated code "|>")
			(reflow "."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,LowerIdent,Comma,OpenRound,LowerIdent,OpArrow,LowerIdent,CloseRound,OpArrow,LowerIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,Comma,LowerIdent,OpBar,OpenCurly,LowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,CloseCurly,
LowerIdent,OpAssign,Int,OpArrow,LowerIdent,NoSpaceOpenRound,OpBar,LowerIdent,OpBar,OpenCurly,LowerIdent,OpPlus,Int,CloseCurly,CloseRound,
LowerIdent,OpAssign,StringStart,StringPart,OpenStringInterpolation,LowerIdent,CloseStringInterpolation,StringPart,StringEnd,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "call")
			(ty-fn
				(ty-var (raw "a"))
				(ty-fn
					(ty-var (raw "a"))
					(ty-var (raw "b")))
				(ty-var (raw "b"))))
		(s-decl
			(p-ident (raw "call"))
			(e-lambda
				(args
					(p-ident (raw "thing"))
					(p-ident (raw "f")))
				(e-block
					(statements
						(e-apply
							(e-ident (raw "f"))
							(e-ident (raw "thing")))))))
		(s-decl
			(p-ident (raw "y"))
			(e-var-update-call (method "call")
				(target
					(e-int (raw "5")))
				(args
					(e-lambda
						(args
							(p-ident (raw "i")))
						(e-block
							(statements
								(e-binop (op "+")
									(e-ident (raw "i"))
									(e-int (raw "1")))))))))
		(s-decl
			(p-ident (raw "main"))
			(e-string
				(e-string-part (raw ""))
				(e-ident (raw "y"))
				(e-string-part (raw ""))))))
~~~
# FORMATTED
~~~roc
call : a, (a -> b) -> b
call = |thing, f| {
	f(thing)
}

y = (5)->call(
	|i| {
		i + 1
	},
)

main = "${y}"
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "call"))
		(e-lambda
			(args
				(p-assign (ident "thing"))
				(p-assign (ident "f")))
			(e-block
				(e-call (constraint-fn-var 244)
					(e-lookup-local
						(p-assign (ident "f")))
					(e-lookup-local
						(p-assign (ident "thing"))))))
		(annotation
			(ty-fn (effectful false)
				(ty-rigid-var (name "a"))
				(ty-parens
					(ty-fn (effectful false)
						(ty-rigid-var-lookup (ty-rigid-var (name "a")))
						(ty-rigid-var (name "b"))))
				(ty-rigid-var-lookup (ty-rigid-var (name "b"))))))
	(d-let
		(p-assign (ident "y"))
		(e-runtime-error (tag "var_update_call_target_not_binding")))
	(d-let
		(p-assign (ident "main"))
		(e-block
			(s-runtime-error (tag "erroneous_value_expr"))
			(e-runtime-error (tag "erroneous_value_expr")
				(e-literal (string ""))
				(e-runtime-error (tag "erroneous_value_expr"))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "a, (a -> b) -> b"))
		(patt (type "Error"))
		(patt (type "_c")))
	(expressions
		(expr (type "a, (a -> b) -> b"))
		(expr (type "Error"))
		(expr (type "_c"))))
~~~

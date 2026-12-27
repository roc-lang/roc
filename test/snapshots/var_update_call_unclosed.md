# META
~~~ini
description=An unclosed argument list in a malformed var update call ends at the enclosing block, so later definitions still parse
type=snippet
~~~
# SOURCE
~~~roc
f = |items| {
	var $list = items
	$list->(List.append
	$list
}

g = 1
~~~
# EXPECTED
EXPECTED METHOD CALL AFTER `->` - var_update_call_unclosed.md:3:9:3:10
UNUSED VARIABLE - var_update_call_unclosed.md:2:6:2:11
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 3 9) (end 3 10))
		(headline
			(reflow "I was parsing a var update call, and I expected a method call after `->`."))
		(document
			(annotated code "$x->f(args)")
			(reflow " calls the method ")
			(annotated code "f")
			(reflow " on the ")
			(annotated code "var")
			(reflow " binding ")
			(annotated code "$x")
			(reflow " and stores the result back in ")
			(annotated code "$x")
			(reflow ". The right side of ")
			(annotated code "->")
			(reflow " must be one method name followed directly by its arguments in parentheses. To pass a value to a function, use ")
			(annotated code "|>")
			(reflow " instead.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "$items->append(item)")
			(line-break)
			(indent 1)
			(text "value |> next")
			(annotation-end)
			(line-break)
			(line-break)
			(source-region (file "var_update_call_unclosed.md") (start 3 9) (end 3 10) (annotation error) (line-text "\t$list->(List.append"))))
	(report
		(severity warning)
		(title "Unused Variable")
		(region (start 2 6) (end 2 11))
		(headline
			(reflow "Variable ")
			(annotated symbol-unqualified "$list")
			(reflow " is defined here and then never used."))
		(document
			(reflow "If this variable is intentionally unused, rename it to ")
			(annotated symbol-unqualified "_$list")
			(reflow ".")
			(line-break)
			(source-region (file "var_update_call_unclosed.md") (start 2 6) (end 2 11) (annotation error) (line-text "\tvar $list = items")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,LowerIdent,
LowerIdent,OpArrow,NoSpaceOpenRound,UpperIdent,NoSpaceDotLowerIdent,
LowerIdent,
CloseCurly,
LowerIdent,OpAssign,Int,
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
					(p-ident (raw "items")))
				(e-block
					(statements
						(s-var (name "$list")
							(e-ident (raw "items")))
						(e-malformed (reason "expr_var_update_call_expects_method"))))))
		(s-decl
			(p-ident (raw "g"))
			(e-int (raw "1")))))
~~~
# FORMATTED
~~~roc
f = |items| {
	var $list = items
}

g = 1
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
				(e-runtime-error (tag "expr_syntax_error")))))
	(d-let
		(p-assign (ident "g"))
		(e-num (value "1"))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "_arg -> _ret"))
		(patt (type "Dec")))
	(expressions
		(expr (type "_arg -> _ret"))
		(expr (type "Dec"))))
~~~

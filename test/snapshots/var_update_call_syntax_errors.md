# META
~~~ini
description=The right side of `->` must be one method call, and nothing but a `?` may follow it
type=snippet
~~~
# SOURCE
~~~roc
f : List(U64) -> List(U64)
f = |items| {
	var $list = items
	$list->len
	$list->List.append(1)
	$list->(List.append)(2)
	$list->append(3).len()
	$list->append(4).field
	$list->append(5)->append(6)
	$list->drop_first(1)?.len()
	$list
}
~~~
# EXPECTED
EXPECTED METHOD CALL AFTER `->` - var_update_call_syntax_errors.md:4:9:4:12
EXPECTED METHOD CALL AFTER `->` - var_update_call_syntax_errors.md:5:9:5:13
EXPECTED METHOD CALL AFTER `->` - var_update_call_syntax_errors.md:6:9:6:10
VAR UPDATE CALL CANNOT BE CONTINUED - var_update_call_syntax_errors.md:7:18:7:24
VAR UPDATE CALL CANNOT BE CONTINUED - var_update_call_syntax_errors.md:8:18:8:24
VAR UPDATE CALL CANNOT BE CONTINUED - var_update_call_syntax_errors.md:9:18:9:29
VAR UPDATE CALL CANNOT BE CONTINUED - var_update_call_syntax_errors.md:10:23:10:29
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 4 9) (end 4 12))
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
			(reflow "Names that start with lowercase letters are value names or record field names, depending on the surrounding syntax.")
			(line-break)
			(line-break)
			(source-region (file "var_update_call_syntax_errors.md") (start 4 9) (end 4 12) (annotation error) (line-text "\t$list->len"))))
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 5 9) (end 5 13))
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
			(reflow "Names that start with uppercase letters are used for tags, type names, and mod names in Roc.")
			(line-break)
			(line-break)
			(source-region (file "var_update_call_syntax_errors.md") (start 5 9) (end 5 13) (annotation error) (line-text "\t$list->List.append(1)"))))
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 6 9) (end 6 10))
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
			(source-region (file "var_update_call_syntax_errors.md") (start 6 9) (end 6 10) (annotation error) (line-text "\t$list->(List.append)(2)"))))
	(report
		(severity runtime_error)
		(title "Var Update Call Cannot Be Continued")
		(region (start 7 18) (end 7 24))
		(headline
			(reflow "I was parsing a var update call, and I found more syntax attached after its method call."))
		(document
			(reflow "A var update call covers exactly one method call, optionally followed by ")
			(annotated code "?")
			(reflow ". Give its result a name first, and then continue from that name.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "byte = $seed->u8()")
			(line-break)
			(indent 1)
			(text "byte.to_str()")
			(annotation-end)
			(line-break)
			(line-break)
			(source-region (file "var_update_call_syntax_errors.md") (start 7 18) (end 7 24) (annotation error) (line-text "\t$list->append(3).len()"))))
	(report
		(severity runtime_error)
		(title "Var Update Call Cannot Be Continued")
		(region (start 8 18) (end 8 24))
		(headline
			(reflow "I was parsing a var update call, and I found more syntax attached after its method call."))
		(document
			(reflow "A var update call covers exactly one method call, optionally followed by ")
			(annotated code "?")
			(reflow ". Give its result a name first, and then continue from that name.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "byte = $seed->u8()")
			(line-break)
			(indent 1)
			(text "byte.to_str()")
			(annotation-end)
			(line-break)
			(line-break)
			(source-region (file "var_update_call_syntax_errors.md") (start 8 18) (end 8 24) (annotation error) (line-text "\t$list->append(4).field"))))
	(report
		(severity runtime_error)
		(title "Var Update Call Cannot Be Continued")
		(region (start 9 18) (end 9 29))
		(headline
			(reflow "I was parsing a var update call, and I found more syntax attached after its method call."))
		(document
			(reflow "A var update call covers exactly one method call, optionally followed by ")
			(annotated code "?")
			(reflow ". Give its result a name first, and then continue from that name.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "byte = $seed->u8()")
			(line-break)
			(indent 1)
			(text "byte.to_str()")
			(annotation-end)
			(line-break)
			(line-break)
			(source-region (file "var_update_call_syntax_errors.md") (start 9 18) (end 9 29) (annotation error) (line-text "\t$list->append(5)->append(6)"))))
	(report
		(severity runtime_error)
		(title "Var Update Call Cannot Be Continued")
		(region (start 10 23) (end 10 29))
		(headline
			(reflow "I was parsing a var update call, and I found more syntax attached after its method call."))
		(document
			(reflow "A var update call covers exactly one method call, optionally followed by ")
			(annotated code "?")
			(reflow ". Give its result a name first, and then continue from that name.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "byte = $seed->u8()")
			(line-break)
			(indent 1)
			(text "byte.to_str()")
			(annotation-end)
			(line-break)
			(line-break)
			(source-region (file "var_update_call_syntax_errors.md") (start 10 23) (end 10 29) (annotation error) (line-text "\t$list->drop_first(1)?.len()")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,OpArrow,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,LowerIdent,
LowerIdent,OpArrow,LowerIdent,
LowerIdent,OpArrow,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,Int,CloseRound,
LowerIdent,OpArrow,NoSpaceOpenRound,UpperIdent,NoSpaceDotLowerIdent,CloseRound,NoSpaceOpenRound,Int,CloseRound,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,NoSpaceDotLowerIdent,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,NoSpaceOpQuestion,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,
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
						(e-malformed (reason "expr_var_update_call_expects_method"))
						(e-malformed (reason "expr_var_update_call_expects_method"))
						(e-malformed (reason "expr_var_update_call_expects_method"))
						(e-malformed (reason "expr_var_update_call_suffix"))
						(e-malformed (reason "expr_var_update_call_suffix"))
						(e-malformed (reason "expr_var_update_call_suffix"))
						(e-malformed (reason "expr_var_update_call_suffix"))
						(e-ident (raw "$list"))))))))
~~~
# FORMATTED
~~~roc
f : List(U64) -> List(U64)
f = |items| {
	var $list = items

	$list
}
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
				(s-runtime-error (tag "expr_syntax_error"))
				(s-runtime-error (tag "expr_syntax_error"))
				(s-runtime-error (tag "expr_syntax_error"))
				(s-runtime-error (tag "expr_syntax_error"))
				(s-runtime-error (tag "expr_syntax_error"))
				(s-runtime-error (tag "expr_syntax_error"))
				(s-runtime-error (tag "expr_syntax_error"))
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

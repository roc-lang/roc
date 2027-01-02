# META
~~~ini
description=Formatter idempotence test for issue 8851 - chained empty parens with static dispatch
type=snippet
~~~
# SOURCE
~~~roc
a = 0->b().c()
~~~
# EXPECTED
VAR UPDATE CALL CANNOT BE CONTINUED - formatter_idempotence_issue_8851.md:1:11:1:15
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Var Update Call Cannot Be Continued")
		(region (start 1 11) (end 1 15))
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
			(source-region (file "formatter_idempotence_issue_8851.md") (start 1 11) (end 1 15) (annotation error) (line-text "a = 0->b().c()")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,Int,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "a"))
			(e-malformed (reason "expr_var_update_call_suffix")))))
~~~
# FORMATTED
~~~roc
a =
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "a"))
		(e-runtime-error (tag "expr_syntax_error"))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Error")))
	(expressions
		(expr (type "Error"))))
~~~

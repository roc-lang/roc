# META
~~~ini
description=Formatter idempotence test for issue 8851 comment 2 - chained empty parens with tuple dispatch
type=snippet
~~~
# SOURCE
~~~roc
a=()->b()()()
~~~
# EXPECTED
VAR UPDATE CALL CANNOT BE CONTINUED - formatter_idempotence_issue_8851_comment2.md:1:10:1:14
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Var Update Call Cannot Be Continued")
		(region (start 1 10) (end 1 14))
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
			(source-region (file "formatter_idempotence_issue_8851_comment2.md") (start 1 10) (end 1 14) (annotation error) (line-text "a=()->b()()()")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,NoSpaceOpenRound,CloseRound,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,NoSpaceOpenRound,CloseRound,NoSpaceOpenRound,CloseRound,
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

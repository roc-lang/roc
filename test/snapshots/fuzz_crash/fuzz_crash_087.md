# META
~~~ini
description=parser formatter output instability (stable idempotence)
type=file
~~~
# SOURCE
~~~roc
a=(0->b .c())
~~~
# EXPECTED
EXPECTED METHOD CALL AFTER `->` - fuzz_crash_087.md:1:7:1:8
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 1 7) (end 1 8))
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
			(source-region (file "fuzz_crash_087.md") (start 1 7) (end 1 8) (annotation error) (line-text "a=(0->b .c())")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,NoSpaceOpenRound,Int,OpArrow,LowerIdent,DotLowerIdent,NoSpaceOpenRound,CloseRound,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "a"))
			(e-tuple
				(e-malformed (reason "expr_var_update_call_expects_method"))))))
~~~
# FORMATTED
~~~roc
a = ()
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

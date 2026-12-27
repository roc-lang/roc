# META
~~~ini
description=Issue #10056: Unstable formatting with escaped record literal header
type=file
~~~
# SOURCE
~~~roc
d=(0->X .a)
~~~
# EXPECTED
EXPECTED METHOD CALL AFTER `->` - fuzz_crash_092.md:1:7:1:8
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
			(reflow "Names that start with uppercase letters are used for tags, type names, and mod names in Roc.")
			(line-break)
			(line-break)
			(source-region (file "fuzz_crash_092.md") (start 1 7) (end 1 8) (annotation error) (line-text "d=(0->X .a)")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,NoSpaceOpenRound,Int,OpArrow,UpperIdent,DotLowerIdent,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "d"))
			(e-tuple
				(e-malformed (reason "expr_var_update_call_expects_method"))))))
~~~
# FORMATTED
~~~roc
d = ()
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "d"))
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

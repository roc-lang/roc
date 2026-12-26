# META
~~~ini
description=A parenthesized lambda after `->` is not a var update call
type=snippet
~~~
# SOURCE
~~~roc
# Basic lambda after arrow
test1 = 10->(|x| x + 1)

# Lambda ignoring argument
test2 = "hello"->(|_| "world")

# Lambda with if expression
test3 = ""->(|s| if s.is_empty() "empty" else "not empty")
~~~
# EXPECTED
EXPECTED METHOD CALL AFTER `->` - arrow_lambda.md:2:13:2:14
EXPECTED METHOD CALL AFTER `->` - arrow_lambda.md:5:18:5:19
EXPECTED METHOD CALL AFTER `->` - arrow_lambda.md:8:13:8:14
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 2 13) (end 2 14))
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
			(source-region (file "arrow_lambda.md") (start 2 13) (end 2 14) (annotation error) (line-text "test1 = 10->(|x| x + 1)"))))
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 5 18) (end 5 19))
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
			(source-region (file "arrow_lambda.md") (start 5 18) (end 5 19) (annotation error) (line-text "test2 = \"hello\"->(|_| \"world\")"))))
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 8 13) (end 8 14))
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
			(source-region (file "arrow_lambda.md") (start 8 13) (end 8 14) (annotation error) (line-text "test3 = \"\"->(|s| if s.is_empty() \"empty\" else \"not empty\")")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,Int,OpArrow,NoSpaceOpenRound,OpBar,LowerIdent,OpBar,LowerIdent,OpPlus,Int,CloseRound,
LowerIdent,OpAssign,StringStart,StringPart,StringEnd,OpArrow,NoSpaceOpenRound,OpBar,Underscore,OpBar,StringStart,StringPart,StringEnd,CloseRound,
LowerIdent,OpAssign,StringStart,StringPart,StringEnd,OpArrow,NoSpaceOpenRound,OpBar,LowerIdent,OpBar,KwIf,LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,StringStart,StringPart,StringEnd,KwElse,StringStart,StringPart,StringEnd,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "test1"))
			(e-malformed (reason "expr_var_update_call_expects_method")))
		(s-decl
			(p-ident (raw "test2"))
			(e-malformed (reason "expr_var_update_call_expects_method")))
		(s-decl
			(p-ident (raw "test3"))
			(e-malformed (reason "expr_var_update_call_expects_method")))))
~~~
# FORMATTED
~~~roc
# Basic lambda after arrow
test1 =

# Lambda ignoring argument
test2 =

# Lambda with if expression
test3 =
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "test1"))
		(e-runtime-error (tag "expr_syntax_error")))
	(d-let
		(p-assign (ident "test2"))
		(e-runtime-error (tag "expr_syntax_error")))
	(d-let
		(p-assign (ident "test3"))
		(e-runtime-error (tag "expr_syntax_error"))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Error"))
		(patt (type "Error"))
		(patt (type "Error")))
	(expressions
		(expr (type "Error"))
		(expr (type "Error"))
		(expr (type "Error"))))
~~~

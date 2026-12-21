# META
~~~ini
description=Pipe postfix precedence
type=expr
~~~
# SOURCE
~~~roc
(foo |> bar(baz).blah(), foo |> bar(baz)
    .blah(), value |> (|x| x))
~~~
# EXPECTED
VAR UPDATE CALL CANNOT BE CONTINUED - pipe_postfix_precedence.md:2:27:2:34
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Var Update Call Cannot Be Continued")
		(region (start 2 27) (end 2 34))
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
			(source-region (file "pipe_postfix_precedence.md") (start 2 27) (end 2 34) (annotation error) (line-text "    .blah(), value |> (|x| x))")))))
~~~
# TOKENS
~~~zig
OpenRound,LowerIdent,OpPizza,LowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,Comma,LowerIdent,OpPizza,LowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,
DotLowerIdent,NoSpaceOpenRound,CloseRound,Comma,LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,Comma,LowerIdent,OpPizza,OpenRound,OpBar,LowerIdent,OpBar,LowerIdent,CloseRound,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(e-tuple
	(e-arrow-call (target "method-call")
		(e-ident (raw "foo"))
		(e-method-call (method ".blah")
			(receiver
				(e-apply
					(e-ident (raw "bar"))
					(e-ident (raw "baz"))))
			(args)))
	(e-method-call (method ".blah")
		(receiver
			(e-arrow-call
				(e-ident (raw "foo"))
				(e-apply
					(e-ident (raw "bar"))
					(e-ident (raw "baz")))))
		(args))
	(e-malformed (reason "expr_var_update_call_suffix"))
	(e-arrow-call
		(e-ident (raw "value"))
		(e-lambda
			(args
				(p-ident (raw "x")))
			(e-ident (raw "x")))))
~~~
# FORMATTED
~~~roc
(
	foo |> bar(baz).blah(),
	foo |> bar(baz)
		.blah(),
	,
	value |> (|x| x),
)
~~~
# CANONICALIZE
~~~clojure
(e-tuple
	(elems
		(e-method-call (method "blah")
			(receiver
				(e-call
					(e-runtime-error (tag "ident_not_in_scope"))
					(e-runtime-error (tag "ident_not_in_scope"))))
			(args
				(e-runtime-error (tag "ident_not_in_scope"))))
		(e-method-call (method "blah")
			(receiver
				(e-call
					(e-runtime-error (tag "ident_not_in_scope"))
					(e-runtime-error (tag "ident_not_in_scope"))
					(e-runtime-error (tag "ident_not_in_scope"))))
			(args))
		(e-runtime-error (tag "expr_syntax_error"))
		(e-call
			(e-lambda
				(args
					(p-assign (ident "x")))
				(e-lookup-local
					(p-assign (ident "x"))))
			(e-runtime-error (tag "ident_not_in_scope")))))
~~~
# TYPES
~~~clojure
(expr (type "(Error, Error, Error, Error)"))
~~~

# META
~~~ini
description=Static dispatch to builtin-provided methods
type=file
~~~
# SOURCE
~~~roc
main! = |_| True.not()
~~~
# EXPECTED
DOES NOT EXIST - builtins.md:1:13:1:21
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Does Not Exist")
		(region (start 1 13) (end 1 21))
		(headline
			(annotated symbol-unqualified "True.not")
			(reflow " does not exist."))
		(document
			(source-region (file "builtins.md") (start 1 13) (end 1 21) (annotation error) (line-text "main! = |_| True.not()")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,Underscore,OpBar,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "main!"))
			(e-lambda
				(args
					(p-underscore))
				(e-apply
					(e-ident (raw "True.not")))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "echo!"))
		(e-hosted-lambda (symbol "roc_default_echo_line")
			(args
				(p-assign (ident "_echo_arg"))))
		(annotation
			(ty-fn (effectful true)
				(ty-lookup (name "Str") (builtin))
				(ty-record))))
	(d-let
		(p-assign (ident "main!"))
		(e-lambda
			(args
				(p-underscore))
			(e-runtime-error (tag "erroneous_value_expr")))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Str => {}"))
		(patt (type "_arg -> _ret")))
	(expressions
		(expr (type "Str => {}"))
		(expr (type "_arg -> _ret"))))
~~~

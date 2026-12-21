# META
~~~ini
description=Canonicalize panic in canonical_type_keys invariant
type=file
~~~
# SOURCE
~~~roc
main!=|G|"""
.S
~~~
# EXPECTED
UNDECLARED TYPE - fuzz_crash_102.md:1:10:2:3
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Undeclared Type")
		(region (start 1 10) (end 2 3))
		(headline
			(reflow "The type ")
			(annotated code "S")
			(reflow " is not declared in this scope."))
		(document
			(source-region (file "fuzz_crash_102.md") (start 1 10) (end 2 3) (annotation error) (line-text "main!=|G|\"\"\"\n.S")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,UpperIdent,OpBar,MultilineStringStart,StringPart,
DotUpperIdent,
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
					(p-tag (raw "G")))
				(e-typed-multiline-string (type "S")
					(e-string-part (raw "")))))))
~~~
# FORMATTED
~~~roc
main! = |G| \\
	.S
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
				(p-applied-tag))
			(e-runtime-error (tag "undeclared_type")))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Str => {}"))
		(patt (type "[G] -> _ret")))
	(expressions
		(expr (type "Str => {}"))
		(expr (type "[G] -> _ret"))))
~~~

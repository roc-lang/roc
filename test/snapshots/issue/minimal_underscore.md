# META
~~~ini
description=Minimal test - underscore type should become error type
type=snippet
~~~
# SOURCE
~~~roc
BadType := _
~~~
# EXPECTED
UNDERSCORE IN NOMINAL TYPE - minimal_underscore.md:1:12:1:13
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 1 12) (end 1 13))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "minimal_underscore.md") (start 1 12) (end 1 13) (annotation error) (line-text "BadType := _"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead."))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColonEqual,Underscore,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "BadType")
				(args))
			(_))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(s-nominal-decl
		(ty-header (name "BadType"))
		(ty-malformed)))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs)
	(type_decls
		(nominal (type "Error")
			(ty-header (name "BadType"))))
	(expressions))
~~~

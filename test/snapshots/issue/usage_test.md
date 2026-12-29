# META
~~~ini
description=Test if usage affects error type conversion
type=snippet
~~~
# SOURCE
~~~roc
UnusedType := _

UsedType := _

value : UsedType
value = 42
~~~
# EXPECTED
UNDERSCORE IN NOMINAL TYPE - usage_test.md:1:15:1:16
UNDERSCORE IN NOMINAL TYPE - usage_test.md:3:13:3:14
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 1 15) (end 1 16))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "usage_test.md") (start 1 15) (end 1 16) (annotation error) (line-text "UnusedType := _"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 3 13) (end 3 14))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "usage_test.md") (start 3 13) (end 3 14) (annotation error) (line-text "UsedType := _"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead."))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColonEqual,Underscore,
UpperIdent,OpColonEqual,Underscore,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,Int,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "UnusedType")
				(args))
			(_))
		(s-type-decl
			(header (name "UsedType")
				(args))
			(_))
		(s-type-anno (name "value")
			(ty (name "UsedType")))
		(s-decl
			(p-ident (raw "value"))
			(e-int (raw "42")))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "value"))
		(e-runtime-error (tag "erroneous_value_expr"))
		(annotation
			(ty-lookup (name "UsedType") (local))))
	(s-nominal-decl
		(ty-header (name "UnusedType"))
		(ty-malformed))
	(s-nominal-decl
		(ty-header (name "UsedType"))
		(ty-malformed)))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Error")))
	(type_decls
		(nominal (type "Error")
			(ty-header (name "UnusedType")))
		(nominal (type "Error")
			(ty-header (name "UsedType"))))
	(expressions
		(expr (type "Error"))))
~~~

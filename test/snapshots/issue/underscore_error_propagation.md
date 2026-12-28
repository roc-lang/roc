# META
~~~ini
description=Error types should propagate through aliases when underscores are used
type=snippet
~~~
# SOURCE
~~~roc
BadBase := _

BadDerived := BadBase

value : BadDerived
value = "test"

GoodBase := Str

GoodDerived := GoodBase

goodValue : GoodDerived
goodValue = "test"
~~~
# EXPECTED
UNDERSCORE IN NOMINAL TYPE - underscore_error_propagation.md:1:12:1:13
TYPE MISMATCH - underscore_error_propagation.md:13:13:13:19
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
			(source-region (file "underscore_error_propagation.md") (start 1 12) (end 1 13) (annotation error) (line-text "BadBase := _"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 13 13) (end 13 19))
		(headline
			(reflow "This string literal is being used where a non-string type is needed."))
		(document
			(source-region (file "underscore_error_propagation.md") (start 13 13) (end 13 19) (annotation error) (line-text "goodValue = \"test\""))
			(line-break)
			(reflow "Other code expects this to have the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "GoodDerived")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "String literals can only have the type")
			(reflow " ")
			(annotated code "Str")
			(reflow ", or another type with a")
			(reflow " ")
			(annotated code "from_quote")
			(reflow " ")
			(reflow "method."))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColonEqual,Underscore,
UpperIdent,OpColonEqual,UpperIdent,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,StringStart,StringPart,StringEnd,
UpperIdent,OpColonEqual,UpperIdent,
UpperIdent,OpColonEqual,UpperIdent,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,StringStart,StringPart,StringEnd,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "BadBase")
				(args))
			(_))
		(s-type-decl
			(header (name "BadDerived")
				(args))
			(ty (name "BadBase")))
		(s-type-anno (name "value")
			(ty (name "BadDerived")))
		(s-decl
			(p-ident (raw "value"))
			(e-string
				(e-string-part (raw "test"))))
		(s-type-decl
			(header (name "GoodBase")
				(args))
			(ty (name "Str")))
		(s-type-decl
			(header (name "GoodDerived")
				(args))
			(ty (name "GoodBase")))
		(s-type-anno (name "goodValue")
			(ty (name "GoodDerived")))
		(s-decl
			(p-ident (raw "goodValue"))
			(e-string
				(e-string-part (raw "test"))))))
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
			(ty-lookup (name "BadDerived") (local))))
	(d-let
		(p-assign (ident "goodValue"))
		(e-runtime-error (tag "erroneous_value_expr"))
		(annotation
			(ty-lookup (name "GoodDerived") (local))))
	(s-nominal-decl
		(ty-header (name "BadBase"))
		(ty-malformed))
	(s-nominal-decl
		(ty-header (name "BadDerived"))
		(ty-lookup (name "BadBase") (local)))
	(s-nominal-decl
		(ty-header (name "GoodBase"))
		(ty-lookup (name "Str") (builtin)))
	(s-nominal-decl
		(ty-header (name "GoodDerived"))
		(ty-lookup (name "GoodBase") (local))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Error"))
		(patt (type "GoodDerived")))
	(type_decls
		(nominal (type "Error")
			(ty-header (name "BadBase")))
		(nominal (type "Error")
			(ty-header (name "BadDerived")))
		(nominal (type "GoodBase")
			(ty-header (name "GoodBase")))
		(nominal (type "GoodDerived")
			(ty-header (name "GoodDerived"))))
	(expressions
		(expr (type "Error"))
		(expr (type "GoodDerived"))))
~~~

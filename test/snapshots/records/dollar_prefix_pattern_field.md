# META
~~~ini
description=A punned dollar-prefixed record pattern field would bind a new immutable name spelled like a var, which is an error
type=snippet
~~~
# SOURCE
~~~roc
f = |{ $name }| $name
~~~
# EXPECTED
FIELD SHORTHAND NEEDS `VAR` - dollar_prefix_pattern_field.md:1:8:1:13
NAME NOT IN SCOPE - dollar_prefix_pattern_field.md:1:17:1:22
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Field Shorthand Needs `var`")
		(region (start 1 8) (end 1 13))
		(headline
			(reflow "This record field shorthand binds ")
			(annotated symbol-unqualified "$name")
			(reflow " without declaring it with ")
			(annotated keyword "var")
			(reflow "."))
		(document
			(source-region (file "dollar_prefix_pattern_field.md") (start 1 8) (end 1 13) (annotation error) (line-text "f = |{ $name }| $name"))
			(line-break)
			(reflow "Write ")
			(annotated code "var $name")
			(reflow " to bind the field to a new ")
			(annotated keyword "var")
			(reflow ", or ")
			(annotated code "$name: name")
			(reflow " to bind it to a name without ")
			(annotated code "$")
			(reflow ".")))
	(report
		(severity runtime_error)
		(title "Name Not In Scope")
		(region (start 1 17) (end 1 22))
		(headline
			(reflow "Nothing is named ")
			(annotated symbol-unqualified "$name")
			(reflow " in this scope."))
		(document
			(reflow "Is it misspelled, or is there an import missing?")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_pattern_field.md") (start 1 17) (end 1 22) (annotation error) (line-text "f = |{ $name }| $name")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,CloseCurly,OpBar,LowerIdent,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "f"))
			(e-lambda
				(args
					(p-record
						(field (name "$name") (rest false))))
				(e-ident (raw "$name"))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "f"))
		(e-runtime-error (tag "erroneous_value_expr"))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "{ $name: Error } -> _ret")))
	(expressions
		(expr (type "{ $name: Error } -> _ret"))))
~~~

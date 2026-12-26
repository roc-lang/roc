# META
~~~ini
description=A dollar-prefixed punned record pattern field is a single parse error
type=expr
~~~
# SOURCE
~~~roc
|{ $name }| $name
~~~
# EXPECTED
INVALID RECORD FIELD NAME - dollar_prefix_pattern_field.md:1:4:1:9
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 1 4) (end 1 9))
		(headline
			(reflow "Record field names cannot start with `$` or `_$`."))
		(document
			(reflow "Names that start with ")
			(annotated code "$")
			(reflow " or ")
			(annotated code "_$")
			(reflow " are for variables declared with the ")
			(annotated code "var")
			(reflow " keyword, so they cannot be used as record field names. Give the field a name that starts with a lowercase letter instead.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_pattern_field.md") (start 1 4) (end 1 9) (annotation error) (line-text "|{ $name }| $name")))))
~~~
# TOKENS
~~~zig
OpBar,OpenCurly,LowerIdent,CloseCurly,OpBar,LowerIdent,
EndOfFile,
~~~
# PARSE
~~~clojure
(e-lambda
	(args
		(p-record
			(field (name "$name") (rest false))))
	(e-ident (raw "$name")))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(e-lambda
	(args
		(p-record-destructure
			(destructs
				(record-destruct (label "$name") (ident "$name")
					(required
						(p-assign (ident "$name")))))))
	(e-lookup-local
		(p-assign (ident "$name"))))
~~~
# TYPES
~~~clojure
(expr (type "{ $name: a } -> a"))
~~~

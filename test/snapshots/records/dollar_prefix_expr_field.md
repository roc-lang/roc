# META
~~~ini
description=A dollar-prefixed expression record field name is a single parse error
type=expr
~~~
# SOURCE
~~~roc
{ $name: "Ada" }
~~~
# EXPECTED
INVALID RECORD FIELD NAME - dollar_prefix_expr_field.md:1:3:1:8
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 1 3) (end 1 8))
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
			(source-region (file "dollar_prefix_expr_field.md") (start 1 3) (end 1 8) (annotation error) (line-text "{ $name: \"Ada\" }")))))
~~~
# TOKENS
~~~zig
OpenCurly,LowerIdent,OpColon,StringStart,StringPart,StringEnd,CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(e-record
	(field (field "$name")
		(e-string
			(e-string-part (raw "Ada")))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(e-record
	(fields
		(field (name "$name")
			(e-string
				(e-literal (string "Ada"))))))
~~~
# TYPES
~~~clojure
(expr (type "{ $name: Str }"))
~~~

# META
~~~ini
description=A dollar-prefixed record field name is a single parse error
type=expr
~~~
# SOURCE
~~~roc
{ $field : "value" }
~~~
# EXPECTED
INVALID RECORD FIELD NAME - dollar_prefix_field_name.md:1:3:1:9
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 1 3) (end 1 9))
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
			(source-region (file "dollar_prefix_field_name.md") (start 1 3) (end 1 9) (annotation error) (line-text "{ $field : \"value\" }")))))
~~~
# TOKENS
~~~zig
OpenCurly,LowerIdent,OpColon,StringStart,StringPart,StringEnd,CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(e-record
	(field (field "$field")
		(e-string
			(e-string-part (raw "value")))))
~~~
# FORMATTED
~~~roc
{ $field: "value" }
~~~
# CANONICALIZE
~~~clojure
(e-record
	(fields
		(field (name "$field")
			(e-string
				(e-literal (string "value"))))))
~~~
# TYPES
~~~clojure
(expr (type "{ $field: Str }"))
~~~

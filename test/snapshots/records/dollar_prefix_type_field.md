# META
~~~ini
description=A dollar-prefixed record type field name is a single parse error
type=statement
~~~
# SOURCE
~~~roc
Person : { $name : Str }
~~~
# EXPECTED
INVALID RECORD FIELD NAME - dollar_prefix_type_field.md:1:12:1:17
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 1 12) (end 1 17))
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
			(source-region (file "dollar_prefix_type_field.md") (start 1 12) (end 1 17) (annotation error) (line-text "Person : { $name : Str }")))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColon,OpenCurly,LowerIdent,OpColon,UpperIdent,CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(s-type-decl
	(header (name "Person")
		(args))
	(ty-record
		(anno-record-field (name "$name")
			(ty (name "Str")))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(s-alias-decl
		(ty-header (name "Person"))
		(ty-record
			(field (field "$name")
				(ty-lookup (name "Str") (builtin))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs)
	(type_decls
		(alias (type "Person")
			(ty-header (name "Person"))))
	(expressions))
~~~

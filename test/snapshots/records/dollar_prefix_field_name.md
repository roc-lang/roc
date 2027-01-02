# META
~~~ini
description=A dollar-prefixed record field name next to the same name without the dollar sign
type=expr
~~~
# SOURCE
~~~roc
{ $field : "value", field : 1 }
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
OpenCurly,LowerIdent,OpColon,StringStart,StringPart,StringEnd,Comma,LowerIdent,OpColon,Int,CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(e-record
	(field (field "$field")
		(e-string
			(e-string-part (raw "value"))))
	(field (field "field")
		(e-int (raw "1"))))
~~~
# FORMATTED
~~~roc
{ $field: "value", field: 1 }
~~~
# CANONICALIZE
~~~clojure
(e-record
	(fields
		(field (name "$field")
			(e-string
				(e-literal (string "value"))))
		(field (name "field")
			(e-num (value "1")))))
~~~
# TYPES
~~~clojure
(expr (type "{ $field: Str, field: Dec }"))
~~~

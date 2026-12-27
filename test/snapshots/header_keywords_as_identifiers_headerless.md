# META
~~~ini
description=A headerless file may start with a definition or annotation named after a header keyword
type=file
~~~
# SOURCE
~~~roc
platform : Str
platform = "windows"

app = { package: platform }
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,StringStart,StringPart,StringEnd,
LowerIdent,OpAssign,OpenCurly,LowerIdent,OpColon,LowerIdent,CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "platform")
			(ty (name "Str")))
		(s-decl
			(p-ident (raw "platform"))
			(e-string
				(e-string-part (raw "windows"))))
		(s-decl
			(p-ident (raw "app"))
			(e-record
				(field (field "package")
					(e-ident (raw "platform")))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "platform"))
		(e-string
			(e-literal (string "windows")))
		(annotation
			(ty-lookup (name "Str") (builtin))))
	(d-let
		(p-assign (ident "app"))
		(e-record
			(fields
				(field (name "package")
					(e-lookup-local
						(p-assign (ident "platform"))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Str"))
		(patt (type "{ package: Str }")))
	(expressions
		(expr (type "Str"))
		(expr (type "{ package: Str }"))))
~~~

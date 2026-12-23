# META
~~~ini
description=Open record type annotation with named extension
type=statement
~~~
# SOURCE
~~~roc
process_user! : { name : Str, age : U32, ..a } => Str
~~~
# EXPECTED
DECLARATION HAS NO VALUE - type_open_record_named.md:1:1:1:54
# PROBLEMS
~~~clojure
(reports
	(report
		(severity warning)
		(title "Declaration Has No Value")
		(region (start 1 1) (end 1 54))
		(headline
			(reflow "This declaration has a type annotation but no implementation."))
		(document
			(source-region (file "type_open_record_named.md") (start 1 1) (end 1 54) (annotation error) (line-text "process_user! : { name : Str, age : U32, ..a } => Str"))
			(line-break)
			(line-break)
			(reflow "Add a value body here, or put hosted functions in a platform type mod so they are published through the host boundary."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,Comma,DoubleDot,LowerIdent,CloseCurly,OpFatArrow,UpperIdent,
EndOfFile,
~~~
# PARSE
~~~clojure
(s-type-anno (name "process_user!")
	(ty-fn
		(ty-record
			(anno-record-field (name "name")
				(ty (name "Str")))
			(anno-record-field (name "age")
				(ty (name "U32")))
			(ty-record-ext
				(ty-var (raw "a"))))
		(ty (name "Str"))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "process_user!"))
		(e-anno-only)
		(annotation
			(ty-fn (effectful true)
				(ty-record
					(field (field "name")
						(ty-lookup (name "Str") (builtin)))
					(field (field "age")
						(ty-lookup (name "U32") (builtin))))
				(ty-lookup (name "Str") (builtin))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "{ age: U32, name: Str, ..a } => Str")))
	(expressions
		(expr (type "{ age: U32, name: Str, ..a } => Str"))))
~~~

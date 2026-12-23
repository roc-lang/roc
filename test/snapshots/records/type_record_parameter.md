# META
~~~ini
description=Function type annotation with record parameter
type=statement
~~~
# SOURCE
~~~roc
process_things : { name : Str, age : U32, thing: a }, (a -> Str) -> Str
~~~
# EXPECTED
DECLARATION HAS NO VALUE - type_record_parameter.md:1:1:1:72
# PROBLEMS
~~~clojure
(reports
	(report
		(severity warning)
		(title "Declaration Has No Value")
		(region (start 1 1) (end 1 72))
		(headline
			(reflow "This declaration has a type annotation but no implementation."))
		(document
			(source-region (file "type_record_parameter.md") (start 1 1) (end 1 72) (annotation error) (line-text "process_things : { name : Str, age : U32, thing: a }, (a -> Str) -> Str"))
			(line-break)
			(line-break)
			(reflow "Add a value body here, or put hosted functions in a platform type mod so they are published through the host boundary."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,LowerIdent,CloseCurly,Comma,OpenRound,LowerIdent,OpArrow,UpperIdent,CloseRound,OpArrow,UpperIdent,
EndOfFile,
~~~
# PARSE
~~~clojure
(s-type-anno (name "process_things")
	(ty-fn
		(ty-record
			(anno-record-field (name "name")
				(ty (name "Str")))
			(anno-record-field (name "age")
				(ty (name "U32")))
			(anno-record-field (name "thing")
				(ty-var (raw "a"))))
		(ty-fn
			(ty-var (raw "a"))
			(ty (name "Str")))
		(ty (name "Str"))))
~~~
# FORMATTED
~~~roc
process_things : { name : Str, age : U32, thing : a }, (a -> Str) -> Str
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "process_things"))
		(e-anno-only)
		(annotation
			(ty-fn (effectful false)
				(ty-record
					(field (field "name")
						(ty-lookup (name "Str") (builtin)))
					(field (field "age")
						(ty-lookup (name "U32") (builtin)))
					(field (field "thing")
						(ty-rigid-var (name "a"))))
				(ty-parens
					(ty-fn (effectful false)
						(ty-rigid-var-lookup (ty-rigid-var (name "a")))
						(ty-lookup (name "Str") (builtin))))
				(ty-lookup (name "Str") (builtin))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "{ age: U32, name: Str, thing: a }, (a -> Str) -> Str")))
	(expressions
		(expr (type "{ age: U32, name: Str, thing: a }, (a -> Str) -> Str"))))
~~~

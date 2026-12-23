# META
~~~ini
description=Function type annotation returning record
type=statement
~~~
# SOURCE
~~~roc
create_user! : Str, U32 => { name : Str, age : U32, id : U64, active : Bool }
~~~
# EXPECTED
DECLARATION HAS NO VALUE - type_function_return_record.md:1:1:1:78
# PROBLEMS
~~~clojure
(reports
	(report
		(severity warning)
		(title "Declaration Has No Value")
		(region (start 1 1) (end 1 78))
		(headline
			(reflow "This declaration has a type annotation but no implementation."))
		(document
			(source-region (file "type_function_return_record.md") (start 1 1) (end 1 78) (annotation error) (line-text "create_user! : Str, U32 => { name : Str, age : U32, id : U64, active : Bool }"))
			(line-break)
			(line-break)
			(reflow "Add a value body here, or put hosted functions in a platform type mod so they are published through the host boundary."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,Comma,UpperIdent,OpFatArrow,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(s-type-anno (name "create_user!")
	(ty-fn
		(ty (name "Str"))
		(ty (name "U32"))
		(ty-record
			(anno-record-field (name "name")
				(ty (name "Str")))
			(anno-record-field (name "age")
				(ty (name "U32")))
			(anno-record-field (name "id")
				(ty (name "U64")))
			(anno-record-field (name "active")
				(ty (name "Bool"))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "create_user!"))
		(e-anno-only)
		(annotation
			(ty-fn (effectful true)
				(ty-lookup (name "Str") (builtin))
				(ty-lookup (name "U32") (builtin))
				(ty-record
					(field (field "name")
						(ty-lookup (name "Str") (builtin)))
					(field (field "age")
						(ty-lookup (name "U32") (builtin)))
					(field (field "id")
						(ty-lookup (name "U64") (builtin)))
					(field (field "active")
						(ty-lookup (name "Bool") (builtin))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Str, U32 => { active: Bool, age: U32, id: U64, name: Str }")))
	(expressions
		(expr (type "Str, U32 => { active: Bool, age: U32, id: U64, name: Str }"))))
~~~

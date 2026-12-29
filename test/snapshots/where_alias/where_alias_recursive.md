# META
~~~ini
description=A where alias that names itself is rejected
type=snippet
~~~
# SOURCE
~~~roc
a.Looping : where [a.Looping, a.to_str : a -> Str]

describe : a -> Str where [a.Looping]
describe = |value| value.to_str()
~~~
# EXPECTED
RECURSIVE WHERE ALIAS - where_alias_recursive.md:1:21:1:29
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Recursive Where Alias")
		(region (start 1 21) (end 1 29))
		(headline
			(reflow "The where alias")
			(reflow " ")
			(annotated type "Looping")
			(reflow " ")
			(reflow "names itself."))
		(document
			(source-region (file "where_alias_recursive.md") (start 1 21) (end 1 29) (annotation error) (line-text "a.Looping : where [a.Looping, a.to_str : a -> Str]"))
			(line-break)
			(reflow "A where alias is expanded where it is used, so it cannot reach itself, directly or through other where aliases."))))
~~~
# TOKENS
~~~zig
LowerIdent,NoSpaceDotUpperIdent,OpColon,KwWhere,OpenSquare,LowerIdent,NoSpaceDotUpperIdent,Comma,LowerIdent,NoSpaceDotLowerIdent,OpColon,LowerIdent,OpArrow,UpperIdent,CloseSquare,
LowerIdent,OpColon,LowerIdent,OpArrow,UpperIdent,KwWhere,OpenSquare,LowerIdent,NoSpaceDotUpperIdent,CloseSquare,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name ".Looping")
				(args))
			(ty-var (raw "a"))
			(where
				(alias (mod-of "a")
					(ty (name "Looping")))
				(method (mod-of "a") (name "to_str")
					(ty-fn
						(ty-var (raw "a"))
						(ty (name "Str"))))))
		(s-type-anno (name "describe")
			(ty-fn
				(ty-var (raw "a"))
				(ty (name "Str")))
			(where
				(alias (mod-of "a")
					(ty (name "Looping")))))
		(s-decl
			(p-ident (raw "describe"))
			(e-lambda
				(args
					(p-ident (raw "value")))
				(e-method-call (method ".to_str")
					(receiver
						(e-ident (raw "value")))
					(args))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "describe"))
		(e-runtime-error (tag "erroneous_value_expr"))
		(annotation
			(ty-fn (effectful false)
				(ty-rigid-var (name "a"))
				(ty-lookup (name "Str") (builtin)))
			(where
				(alias
					(ty-rigid-var-lookup (ty-rigid-var (name "a")))
					(ty-lookup (name "Looping") (local))))))
	(s-where-alias-decl
		(ty-header (name "Looping"))
		(ty-rigid-var (name "a"))
		(where
			(alias
				(ty-rigid-var-lookup (ty-rigid-var (name "a")))
				(ty-lookup (name "Looping") (local)))
			(method (ty-rigid-var-lookup (ty-rigid-var (name "a"))) (name "to_str")
				(ty-fn (effectful false)
					(ty-rigid-var-lookup (ty-rigid-var (name "a")))
					(ty-lookup (name "Str") (builtin)))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Error -> Str")))
	(type_decls
		(where-alias (type "Error")
			(ty-header (name "Looping"))))
	(expressions
		(expr (type "Error -> Str"))))
~~~

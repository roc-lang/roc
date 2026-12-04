# META
~~~ini
description=where_clauses (10)
type=snippet
~~~
# SOURCE
~~~roc
import Decode exposing [Decode]

decode_things # After member name
	: # After colon
		List(List(U8)) -> List(a) # After anno
			where # after where
				[a.Decode]
~~~
# EXPECTED
MOD NOT FOUND - where_clauses_10.md:1:1:1:32
MOD NOT FOUND - where_clauses_10.md:7:7:7:14
DECLARATION HAS NO VALUE - where_clauses_10.md:3:1:7:15
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Mod Not Found")
		(region (start 1 1) (end 1 32))
		(headline
			(text "The mod ")
			(annotated code "Decode")
			(reflow " was not found in this Roc project."))
		(document
			(source-region (file "where_clauses_10.md") (start 1 1) (end 1 32) (annotation error) (line-text "import Decode exposing [Decode]"))))
	(report
		(severity runtime_error)
		(title "Mod Not Found")
		(region (start 7 7) (end 7 14))
		(headline
			(text "This ")
			(annotated code "Decode")
			(reflow " type is declared to be in ")
			(annotated code "Decode")
			(reflow ", which does not exist."))
		(document
			(source-region (file "where_clauses_10.md") (start 7 7) (end 7 14) (annotation error) (line-text "\t\t\t\t[a.Decode]"))))
	(report
		(severity warning)
		(title "Declaration Has No Value")
		(region (start 3 1) (end 7 15))
		(headline
			(reflow "This declaration has a type annotation but no implementation."))
		(document
			(source-region (file "where_clauses_10.md") (start 3 1) (end 7 15) (annotation error) (line-text "decode_things # After member name\n\t: # After colon\n\t\tList(List(U8)) -> List(a) # After anno\n\t\t\twhere # after where\n\t\t\t\t[a.Decode]"))
			(line-break)
			(line-break)
			(reflow "Add a value body here, or put hosted functions in a platform type mod so they are published through the host boundary."))))
~~~
# TOKENS
~~~zig
KwImport,UpperIdent,KwExposing,OpenSquare,UpperIdent,CloseSquare,
LowerIdent,
OpColon,
UpperIdent,NoSpaceOpenRound,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,CloseRound,OpArrow,UpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,
KwWhere,
OpenSquare,LowerIdent,NoSpaceDotUpperIdent,CloseSquare,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-import (raw "Decode")
			(exposing
				(exposed-upper-ident (text "Decode"))))
		(s-type-anno (name "decode_things")
			(ty-fn
				(ty-apply
					(ty (name "List"))
					(ty-apply
						(ty (name "List"))
						(ty (name "U8"))))
				(ty-apply
					(ty (name "List"))
					(ty-var (raw "a"))))
			(where
				(alias (mod-of "a")
					(ty (name "Decode")))))))
~~~
# FORMATTED
~~~roc
import Decode exposing [Decode]

decode_things # After member name
	: # After colon
		List(List(U8)) -> List(a) # After anno
			where # after where
			[
				a.Decode,
			]
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "decode_things"))
		(e-runtime-error (tag "erroneous_value_expr"))
		(annotation
			(ty-fn (effectful false)
				(ty-apply (name "List") (builtin)
					(ty-apply (name "List") (builtin)
						(ty-lookup (name "U8") (builtin))))
				(ty-apply (name "List") (builtin)
					(ty-rigid-var (name "a"))))
			(where
				(alias
					(ty-rigid-var-lookup (ty-rigid-var (name "a")))
					(ty-malformed)))))
	(s-import (mod "Decode") (alias "Decode")
		(exposes
			(exposed (name "Decode") (wildcard false)))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "List(List(U8)) -> List(Error)")))
	(expressions
		(expr (type "List(List(U8)) -> List(Error)"))))
~~~

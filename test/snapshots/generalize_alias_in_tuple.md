# META
~~~ini
description=A tuple constant holding references to a polymorphic function, destructured; one element is then used at two types
type=snippet
~~~
# SOURCE
~~~roc
id = |x| x

t = (id, id)

main = {
    (a, b) = t
    (a(1), a("x"), b(2))
}
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,
LowerIdent,OpAssign,OpenRound,LowerIdent,Comma,LowerIdent,CloseRound,
LowerIdent,OpAssign,OpenCurly,
OpenRound,LowerIdent,Comma,LowerIdent,CloseRound,OpAssign,LowerIdent,
OpenRound,LowerIdent,NoSpaceOpenRound,Int,CloseRound,Comma,LowerIdent,NoSpaceOpenRound,StringStart,StringPart,StringEnd,CloseRound,Comma,LowerIdent,NoSpaceOpenRound,Int,CloseRound,CloseRound,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "id"))
			(e-lambda
				(args
					(p-ident (raw "x")))
				(e-ident (raw "x"))))
		(s-decl
			(p-ident (raw "t"))
			(e-tuple
				(e-ident (raw "id"))
				(e-ident (raw "id"))))
		(s-decl
			(p-ident (raw "main"))
			(e-block
				(statements
					(s-decl
						(p-tuple
							(p-ident (raw "a"))
							(p-ident (raw "b")))
						(e-ident (raw "t")))
					(e-tuple
						(e-apply
							(e-ident (raw "a"))
							(e-int (raw "1")))
						(e-apply
							(e-ident (raw "a"))
							(e-string
								(e-string-part (raw "x"))))
						(e-apply
							(e-ident (raw "b"))
							(e-int (raw "2")))))))))
~~~
# FORMATTED
~~~roc
id = |x| x

t = (id, id)

main = {
	(a, b) = t
	(a(1), a("x"), b(2))
}
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "id"))
		(e-lambda
			(args
				(p-assign (ident "x")))
			(e-lookup-local
				(p-assign (ident "x")))))
	(d-let
		(p-assign (ident "t"))
		(e-tuple
			(elems
				(e-lookup-local
					(p-assign (ident "id")))
				(e-lookup-local
					(p-assign (ident "id"))))))
	(d-let
		(p-assign (ident "main"))
		(e-block
			(s-let
				(p-tuple
					(patterns
						(p-assign (ident "a"))
						(p-assign (ident "b"))))
				(e-lookup-local
					(p-assign (ident "t"))))
			(e-tuple
				(elems
					(e-call (constraint-fn-var 245)
						(e-lookup-local
							(p-assign (ident "a")))
						(e-num (value "1")))
					(e-call (constraint-fn-var 248)
						(e-lookup-local
							(p-assign (ident "a")))
						(e-string
							(e-literal (string "x"))))
					(e-call (constraint-fn-var 251)
						(e-lookup-local
							(p-assign (ident "b")))
						(e-num (value "2"))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "c -> c"))
		(patt (type "((c -> c), (d -> d))"))
		(patt (type "(Dec, Str, Dec)")))
	(expressions
		(expr (type "c -> c"))
		(expr (type "((c -> c), (d -> d))"))
		(expr (type "(Dec, Str, Dec)"))))
~~~

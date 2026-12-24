# META
~~~ini
description=A directly self-recursive nominal declaration with no tag/record indirection is rejected at the declaration
type=snippet
~~~
# SOURCE
~~~roc
T := (T, U64)

t : T
t = T.((t, 1))
~~~
# EXPECTED
INVALID ASSIGNMENT TO ITSELF - recursion_infinite_self.md:4:9:4:10
INVALID RECURSIVE TYPE - recursion_infinite_self.md:1:1:1:14
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Invalid Assignment To Itself")
		(region (start 4 9) (end 4 10))
		(headline
			(reflow "The value ")
			(annotated symbol-unqualified "t")
			(reflow " is assigned to itself, which would cause an infinite loop at runtime."))
		(document
			(reflow "Only functions can reference themselves (for recursion). For non-function values, the right-hand side must be fully computable without referring to the value being assigned.")
			(line-break)
			(line-break)
			(source-region (file "recursion_infinite_self.md") (start 4 9) (end 4 10) (annotation error) (line-text "t = T.((t, 1))"))))
	(report
		(severity runtime_error)
		(title "Invalid Recursive Type")
		(region (start 1 1) (end 1 14))
		(headline
			(reflow "The nominal type")
			(reflow " ")
			(annotated type "T")
			(reflow " ")
			(reflow "refers to itself in a way that would make it infinite."))
		(document
			(source-region (file "recursion_infinite_self.md") (start 1 1) (end 1 14) (annotation error) (line-text "T := (T, U64)"))
			(line-break)
			(reflow "Its definition is:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "(T, U64)")
			(annotation-end)
			(line-break)
			(line-break)
			(annotated emphasis "Hint:")
			(reflow " ")
			(reflow "Recursion in a nominal type is only allowed inside a tag union payload or record field—for example")
			(reflow " ")
			(annotated code "ConsList(a) := [Nil, Cons(a, ConsList(a))]")
			(reflow "."))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColonEqual,OpenRound,UpperIdent,Comma,UpperIdent,CloseRound,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,UpperIdent,Dot,NoSpaceOpenRound,NoSpaceOpenRound,LowerIdent,Comma,Int,CloseRound,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "T")
				(args))
			(ty-tuple
				(ty (name "T"))
				(ty (name "U64"))))
		(s-type-anno (name "t")
			(ty (name "T")))
		(s-decl
			(p-ident (raw "t"))
			(e-nominal-apply
				(mapper (e-tag (raw "T")))
				(e-tuple
					(e-ident (raw "t"))
					(e-int (raw "1")))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "t"))
		(e-runtime-error (tag "erroneous_value_expr")
			(e-runtime-error (tag "erroneous_value_expr")))
		(annotation
			(ty-lookup (name "T") (local))))
	(s-nominal-decl
		(ty-header (name "T"))
		(ty-tuple
			(ty-lookup (name "T") (local))
			(ty-lookup (name "U64") (builtin)))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Error")))
	(type_decls
		(nominal (type "Error")
			(ty-header (name "T"))))
	(expressions
		(expr (type "Error"))))
~~~

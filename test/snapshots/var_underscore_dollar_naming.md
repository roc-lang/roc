# META
~~~ini
description=Names starting with `_$` are intentionally unused vars: reassigning one is not a use, reading one warns, and naming mismatches suggest the matching `_` or `_$` spelling
type=snippet
~~~
# SOURCE
~~~roc
f : U64 -> U64
f = |n| {
	var _$reassigned = 0
	_$reassigned = 1
	var _$read = 0
	var _plain = 0
	_$immutable = 0
	n + _$read
}

g : _$a -> _$a
g = |x| x

h : U64, U64, U64 -> U64
h = |var _$unused, var _param, y| y
~~~
# EXPECTED
VAR NAME MISSING `$` - var_underscore_dollar_naming.md:6:6:6:12
DOLLAR PREFIX WITHOUT `VAR` - var_underscore_dollar_naming.md:7:2:7:13
UNDERSCORE VARIABLE USED - var_underscore_dollar_naming.md:8:6:8:12
TYPE VARIABLE STARTING WITH DOLLAR - var_underscore_dollar_naming.md:11:5:11:8
VAR NAME MISSING `$` - var_underscore_dollar_naming.md:15:24:15:30
# PROBLEMS
~~~clojure
(reports
	(report
		(severity warning)
		(title "Var Name Missing `$`")
		(region (start 6 6) (end 6 12))
		(headline
			(reflow "The mutable binding ")
			(annotated symbol-unqualified "_plain")
			(reflow " is declared with ")
			(annotated keyword "var")
			(reflow " but its name does not start with ")
			(annotated code "$")
			(reflow "."))
		(document
			(reflow "Rename this binding and all of its uses to ")
			(annotated symbol-unqualified "_$plain")
			(reflow ". The name is only a convention; mutability comes from the ")
			(annotated keyword "var")
			(reflow " declaration.")
			(line-break)
			(line-break)
			(source-region (file "var_underscore_dollar_naming.md") (start 6 6) (end 6 12) (annotation warning) (line-text "\tvar _plain = 0"))))
	(report
		(severity warning)
		(title "Dollar Prefix Without `var`")
		(region (start 7 2) (end 7 13))
		(headline
			(reflow "The immutable binding ")
			(annotated symbol-unqualified "_$immutable")
			(reflow " starts with ")
			(annotated code "$")
			(reflow " but is not declared with ")
			(annotated keyword "var")
			(reflow "."))
		(document
			(reflow "Either rename this binding and all of its uses to ")
			(annotated symbol-unqualified "_immutable")
			(reflow ", or declare it with ")
			(annotated keyword "var")
			(reflow " if it should be mutable.")
			(line-break)
			(line-break)
			(source-region (file "var_underscore_dollar_naming.md") (start 7 2) (end 7 13) (annotation warning) (line-text "\t_$immutable = 0"))))
	(report
		(severity warning)
		(title "Underscore Variable Used")
		(region (start 8 6) (end 8 12))
		(headline
			(reflow "Variable ")
			(annotated symbol-unqualified "_$read")
			(reflow " is prefixed with an underscore but is actually used."))
		(document
			(reflow "Variables prefixed with ")
			(annotated symbol-unqualified "_")
			(reflow " are intended to be unused. Remove the underscore prefix: ")
			(annotated symbol-unqualified "$read")
			(reflow ".")
			(line-break)
			(line-break)
			(source-region (file "var_underscore_dollar_naming.md") (start 8 6) (end 8 12) (annotation warning) (line-text "\tn + _$read"))))
	(report
		(severity warning)
		(title "Type Variable Starting With Dollar")
		(region (start 11 5) (end 11 8))
		(headline
			(reflow "The type variable ")
			(annotated code "_$a")
			(reflow " starts with ")
			(annotated code "$")
			(reflow "."))
		(document
			(source-region (file "var_underscore_dollar_naming.md") (start 11 5) (end 11 8) (annotation error) (line-text "g : _$a -> _$a"))
			(line-break)
			(reflow "The ")
			(annotated code "$")
			(reflow " prefix is only for variables declared with ")
			(annotated keyword "var")
			(reflow ", and type variables can never be reassigned. Rename it to ")
			(annotated code "_a")
			(reflow " instead.")))
	(report
		(severity warning)
		(title "Var Name Missing `$`")
		(region (start 15 24) (end 15 30))
		(headline
			(reflow "The mutable binding ")
			(annotated symbol-unqualified "_param")
			(reflow " is declared with ")
			(annotated keyword "var")
			(reflow " but its name does not start with ")
			(annotated code "$")
			(reflow "."))
		(document
			(reflow "Rename this binding and all of its uses to ")
			(annotated symbol-unqualified "_$param")
			(reflow ". The name is only a convention; mutability comes from the ")
			(annotated keyword "var")
			(reflow " declaration.")
			(line-break)
			(line-break)
			(source-region (file "var_underscore_dollar_naming.md") (start 15 24) (end 15 30) (annotation warning) (line-text "h = |var _$unused, var _param, y| y")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,Int,
LowerIdent,OpAssign,Int,
KwVar,LowerIdent,OpAssign,Int,
KwVar,NamedUnderscore,OpAssign,Int,
LowerIdent,OpAssign,Int,
LowerIdent,OpPlus,LowerIdent,
CloseCurly,
LowerIdent,OpColon,LowerIdent,OpArrow,LowerIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,
LowerIdent,OpColon,UpperIdent,Comma,UpperIdent,Comma,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,KwVar,LowerIdent,Comma,KwVar,NamedUnderscore,Comma,LowerIdent,OpBar,LowerIdent,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "f")
			(ty-fn
				(ty (name "U64"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "f"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-block
					(statements
						(s-var (name "_$reassigned")
							(e-int (raw "0")))
						(s-decl
							(p-ident (raw "_$reassigned"))
							(e-int (raw "1")))
						(s-var (name "_$read")
							(e-int (raw "0")))
						(s-var (name "_plain")
							(e-int (raw "0")))
						(s-decl
							(p-ident (raw "_$immutable"))
							(e-int (raw "0")))
						(e-binop (op "+")
							(e-ident (raw "n"))
							(e-ident (raw "_$read")))))))
		(s-type-anno (name "g")
			(ty-fn
				(ty-var (raw "_$a"))
				(ty-var (raw "_$a"))))
		(s-decl
			(p-ident (raw "g"))
			(e-lambda
				(args
					(p-ident (raw "x")))
				(e-ident (raw "x"))))
		(s-type-anno (name "h")
			(ty-fn
				(ty (name "U64"))
				(ty (name "U64"))
				(ty (name "U64"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "h"))
			(e-lambda
				(args
					(p-var-ident (raw "_$unused"))
					(p-var-ident (raw "_param"))
					(p-ident (raw "y")))
				(e-ident (raw "y"))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "f"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-block
				(s-var
					(p-var-assign (ident "_$reassigned"))
					(e-num (value "0")))
				(s-reassign
					(p-var-assign (ident "_$reassigned"))
					(e-num (value "1")))
				(s-var
					(p-var-assign (ident "_$read"))
					(e-num (value "0")))
				(s-var
					(p-var-assign (ident "_plain"))
					(e-num (value "0")))
				(s-let
					(p-assign (ident "_$immutable"))
					(e-num (value "0")))
				(e-dispatch-call (method "plus") (constraint-fn-var 259)
					(receiver
						(e-lookup-local
							(p-assign (ident "n"))))
					(args
						(e-lookup-local
							(p-var-assign (ident "_$read")))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin)))))
	(d-let
		(p-assign (ident "g"))
		(e-lambda
			(args
				(p-assign (ident "x")))
			(e-lookup-local
				(p-assign (ident "x"))))
		(annotation
			(ty-fn (effectful false)
				(ty-rigid-var (name "_$a"))
				(ty-rigid-var-lookup (ty-rigid-var (name "_$a"))))))
	(d-let
		(p-assign (ident "h"))
		(e-lambda
			(args
				(p-var-assign (ident "_$unused"))
				(p-var-assign (ident "_param"))
				(p-assign (ident "y")))
			(e-lookup-local
				(p-assign (ident "y"))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "U64 -> U64"))
		(patt (type "_$a -> _$a"))
		(patt (type "U64, U64, U64 -> U64")))
	(expressions
		(expr (type "U64 -> U64"))
		(expr (type "_$a -> _$a"))
		(expr (type "U64, U64, U64 -> U64"))))
~~~

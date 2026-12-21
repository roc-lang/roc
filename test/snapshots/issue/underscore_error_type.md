# META
~~~ini
description=Type declarations with underscores should become error types that fail unification
type=snippet
~~~
# SOURCE
~~~roc
BadType := _

foo : BadType
foo = 42

BadList := List(_)

bar : BadList
bar = [1, 2, 3]

BadRecord := { field: _, other: U32 }

baz : BadRecord
baz = { field: "hi", other: 5 }

BadFunction := _ -> _

qux : BadFunction
qux = |x| x

BadTuple := (_, U32)

quux : BadTuple
quux = ("hello", 42)
~~~
# EXPECTED
UNDERSCORE IN NOMINAL TYPE - underscore_error_type.md:1:12:1:13
UNDERSCORE IN NOMINAL TYPE - underscore_error_type.md:6:17:6:18
UNDERSCORE IN NOMINAL TYPE - underscore_error_type.md:6:12:6:16
UNDERSCORE IN NOMINAL TYPE - underscore_error_type.md:11:23:11:24
UNDERSCORE IN NOMINAL TYPE - underscore_error_type.md:16:16:16:17
UNDERSCORE IN NOMINAL TYPE - underscore_error_type.md:16:21:16:22
UNDERSCORE IN NOMINAL TYPE - underscore_error_type.md:21:14:21:15
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 1 12) (end 1 13))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_error_type.md") (start 1 12) (end 1 13) (annotation error) (line-text "BadType := _"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 6 17) (end 6 18))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_error_type.md") (start 6 17) (end 6 18) (annotation error) (line-text "BadList := List(_)"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 6 12) (end 6 16))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_error_type.md") (start 6 12) (end 6 16) (annotation error) (line-text "BadList := List(_)"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 11 23) (end 11 24))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_error_type.md") (start 11 23) (end 11 24) (annotation error) (line-text "BadRecord := { field: _, other: U32 }"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 16 16) (end 16 17))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_error_type.md") (start 16 16) (end 16 17) (annotation error) (line-text "BadFunction := _ -> _"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 16 21) (end 16 22))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_error_type.md") (start 16 21) (end 16 22) (annotation error) (line-text "BadFunction := _ -> _"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 21 14) (end 21 15))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_error_type.md") (start 21 14) (end 21 15) (annotation error) (line-text "BadTuple := (_, U32)"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead."))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColonEqual,Underscore,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,Int,
UpperIdent,OpColonEqual,UpperIdent,NoSpaceOpenRound,Underscore,CloseRound,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,OpenSquare,Int,Comma,Int,Comma,Int,CloseSquare,
UpperIdent,OpColonEqual,OpenCurly,LowerIdent,OpColon,Underscore,Comma,LowerIdent,OpColon,UpperIdent,CloseCurly,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,OpenCurly,LowerIdent,OpColon,StringStart,StringPart,StringEnd,Comma,LowerIdent,OpColon,Int,CloseCurly,
UpperIdent,OpColonEqual,Underscore,OpArrow,Underscore,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,
UpperIdent,OpColonEqual,OpenRound,Underscore,Comma,UpperIdent,CloseRound,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,OpenRound,StringStart,StringPart,StringEnd,Comma,Int,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "BadType")
				(args))
			(_))
		(s-type-anno (name "foo")
			(ty (name "BadType")))
		(s-decl
			(p-ident (raw "foo"))
			(e-int (raw "42")))
		(s-type-decl
			(header (name "BadList")
				(args))
			(ty-apply
				(ty (name "List"))
				(_)))
		(s-type-anno (name "bar")
			(ty (name "BadList")))
		(s-decl
			(p-ident (raw "bar"))
			(e-list
				(e-int (raw "1"))
				(e-int (raw "2"))
				(e-int (raw "3"))))
		(s-type-decl
			(header (name "BadRecord")
				(args))
			(ty-record
				(anno-record-field (name "field")
					(_))
				(anno-record-field (name "other")
					(ty (name "U32")))))
		(s-type-anno (name "baz")
			(ty (name "BadRecord")))
		(s-decl
			(p-ident (raw "baz"))
			(e-record
				(field (field "field")
					(e-string
						(e-string-part (raw "hi"))))
				(field (field "other")
					(e-int (raw "5")))))
		(s-type-decl
			(header (name "BadFunction")
				(args))
			(ty-fn
				(_)
				(_)))
		(s-type-anno (name "qux")
			(ty (name "BadFunction")))
		(s-decl
			(p-ident (raw "qux"))
			(e-lambda
				(args
					(p-ident (raw "x")))
				(e-ident (raw "x"))))
		(s-type-decl
			(header (name "BadTuple")
				(args))
			(ty-tuple
				(_)
				(ty (name "U32"))))
		(s-type-anno (name "quux")
			(ty (name "BadTuple")))
		(s-decl
			(p-ident (raw "quux"))
			(e-tuple
				(e-string
					(e-string-part (raw "hello")))
				(e-int (raw "42"))))))
~~~
# FORMATTED
~~~roc
BadType := _

foo : BadType
foo = 42

BadList := List(_)

bar : BadList
bar = [1, 2, 3]

BadRecord := { field : _, other : U32 }

baz : BadRecord
baz = { field: "hi", other: 5 }

BadFunction := _ -> _

qux : BadFunction
qux = |x| x

BadTuple := (_, U32)

quux : BadTuple
quux = ("hello", 42)
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "foo"))
		(e-runtime-error (tag "erroneous_value_expr"))
		(annotation
			(ty-lookup (name "BadType") (local))))
	(d-let
		(p-assign (ident "bar"))
		(e-runtime-error (tag "erroneous_value_expr"))
		(annotation
			(ty-lookup (name "BadList") (local))))
	(d-let
		(p-assign (ident "baz"))
		(e-runtime-error (tag "erroneous_value_expr"))
		(annotation
			(ty-lookup (name "BadRecord") (local))))
	(d-let
		(p-assign (ident "qux"))
		(e-runtime-error (tag "erroneous_value_expr"))
		(annotation
			(ty-lookup (name "BadFunction") (local))))
	(d-let
		(p-assign (ident "quux"))
		(e-runtime-error (tag "erroneous_value_expr"))
		(annotation
			(ty-lookup (name "BadTuple") (local))))
	(s-nominal-decl
		(ty-header (name "BadType"))
		(ty-malformed))
	(s-nominal-decl
		(ty-header (name "BadList"))
		(ty-apply (name "List") (builtin)
			(ty-malformed)))
	(s-nominal-decl
		(ty-header (name "BadRecord"))
		(ty-record
			(field (field "field")
				(ty-malformed))
			(field (field "other")
				(ty-lookup (name "U32") (builtin)))))
	(s-nominal-decl
		(ty-header (name "BadFunction"))
		(ty-fn (effectful false)
			(ty-malformed)
			(ty-malformed)))
	(s-nominal-decl
		(ty-header (name "BadTuple"))
		(ty-tuple
			(ty-malformed)
			(ty-lookup (name "U32") (builtin)))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Error"))
		(patt (type "Error"))
		(patt (type "Error"))
		(patt (type "Error"))
		(patt (type "Error")))
	(type_decls
		(nominal (type "Error")
			(ty-header (name "BadType")))
		(nominal (type "Error")
			(ty-header (name "BadList")))
		(nominal (type "Error")
			(ty-header (name "BadRecord")))
		(nominal (type "Error")
			(ty-header (name "BadFunction")))
		(nominal (type "Error")
			(ty-header (name "BadTuple"))))
	(expressions
		(expr (type "Error"))
		(expr (type "Error"))
		(expr (type "Error"))
		(expr (type "Error"))
		(expr (type "Error"))))
~~~

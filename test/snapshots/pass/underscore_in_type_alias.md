# META
~~~ini
description=Type aliases should not contain underscores (_) as they represent 'I don't care' types, which doesn't make sense when declaring a type.
type=snippet
~~~
# SOURCE
~~~roc
MyType : _

OtherType := _

ComplexType := List(_)

RecordType := { field: _, other: U32 }

FunctionType := _ -> _

TupleType := (_, U32, _)

TagType := [Some(_), None]
~~~
# EXPECTED
UNDERSCORE IN TYPE ALIAS - underscore_in_type_alias.md:1:10:1:11
UNDERSCORE IN NOMINAL TYPE - underscore_in_type_alias.md:3:14:3:15
UNDERSCORE IN NOMINAL TYPE - underscore_in_type_alias.md:5:21:5:22
UNDERSCORE IN NOMINAL TYPE - underscore_in_type_alias.md:5:16:5:20
UNDERSCORE IN NOMINAL TYPE - underscore_in_type_alias.md:7:24:7:25
UNDERSCORE IN NOMINAL TYPE - underscore_in_type_alias.md:9:17:9:18
UNDERSCORE IN NOMINAL TYPE - underscore_in_type_alias.md:9:22:9:23
UNDERSCORE IN NOMINAL TYPE - underscore_in_type_alias.md:11:15:11:16
UNDERSCORE IN NOMINAL TYPE - underscore_in_type_alias.md:11:23:11:24
UNDERSCORE IN NOMINAL TYPE - underscore_in_type_alias.md:13:18:13:19
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Underscore In Type Alias")
		(region (start 1 10) (end 1 11))
		(headline
			(reflow "Underscores are not allowed in type alias declarations."))
		(document
			(source-region (file "underscore_in_type_alias.md") (start 1 10) (end 1 11) (annotation error) (line-text "MyType : _"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 3 14) (end 3 15))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_type_alias.md") (start 3 14) (end 3 15) (annotation error) (line-text "OtherType := _"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 5 21) (end 5 22))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_type_alias.md") (start 5 21) (end 5 22) (annotation error) (line-text "ComplexType := List(_)"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 5 16) (end 5 20))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_type_alias.md") (start 5 16) (end 5 20) (annotation error) (line-text "ComplexType := List(_)"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 7 24) (end 7 25))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_type_alias.md") (start 7 24) (end 7 25) (annotation error) (line-text "RecordType := { field: _, other: U32 }"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 9 17) (end 9 18))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_type_alias.md") (start 9 17) (end 9 18) (annotation error) (line-text "FunctionType := _ -> _"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 9 22) (end 9 23))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_type_alias.md") (start 9 22) (end 9 23) (annotation error) (line-text "FunctionType := _ -> _"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 11 15) (end 11 16))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_type_alias.md") (start 11 15) (end 11 16) (annotation error) (line-text "TupleType := (_, U32, _)"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 11 23) (end 11 24))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_type_alias.md") (start 11 23) (end 11 24) (annotation error) (line-text "TupleType := (_, U32, _)"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 13 18) (end 13 19))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_type_alias.md") (start 13 18) (end 13 19) (annotation error) (line-text "TagType := [Some(_), None]"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead."))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColon,Underscore,
UpperIdent,OpColonEqual,Underscore,
UpperIdent,OpColonEqual,UpperIdent,NoSpaceOpenRound,Underscore,CloseRound,
UpperIdent,OpColonEqual,OpenCurly,LowerIdent,OpColon,Underscore,Comma,LowerIdent,OpColon,UpperIdent,CloseCurly,
UpperIdent,OpColonEqual,Underscore,OpArrow,Underscore,
UpperIdent,OpColonEqual,OpenRound,Underscore,Comma,UpperIdent,Comma,Underscore,CloseRound,
UpperIdent,OpColonEqual,OpenSquare,UpperIdent,NoSpaceOpenRound,Underscore,CloseRound,Comma,UpperIdent,CloseSquare,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "MyType")
				(args))
			(_))
		(s-type-decl
			(header (name "OtherType")
				(args))
			(_))
		(s-type-decl
			(header (name "ComplexType")
				(args))
			(ty-apply
				(ty (name "List"))
				(_)))
		(s-type-decl
			(header (name "RecordType")
				(args))
			(ty-record
				(anno-record-field (name "field")
					(_))
				(anno-record-field (name "other")
					(ty (name "U32")))))
		(s-type-decl
			(header (name "FunctionType")
				(args))
			(ty-fn
				(_)
				(_)))
		(s-type-decl
			(header (name "TupleType")
				(args))
			(ty-tuple
				(_)
				(ty (name "U32"))
				(_)))
		(s-type-decl
			(header (name "TagType")
				(args))
			(ty-tag-union
				(tags
					(ty-apply
						(ty (name "Some"))
						(_))
					(ty (name "None")))))))
~~~
# FORMATTED
~~~roc
MyType : _

OtherType := _

ComplexType := List(_)

RecordType := { field : _, other : U32 }

FunctionType := _ -> _

TupleType := (_, U32, _)

TagType := [Some(_), None]
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(s-alias-decl
		(ty-header (name "MyType"))
		(ty-malformed))
	(s-nominal-decl
		(ty-header (name "OtherType"))
		(ty-malformed))
	(s-nominal-decl
		(ty-header (name "ComplexType"))
		(ty-apply (name "List") (builtin)
			(ty-malformed)))
	(s-nominal-decl
		(ty-header (name "RecordType"))
		(ty-record
			(field (field "field")
				(ty-malformed))
			(field (field "other")
				(ty-lookup (name "U32") (builtin)))))
	(s-nominal-decl
		(ty-header (name "FunctionType"))
		(ty-fn (effectful false)
			(ty-malformed)
			(ty-malformed)))
	(s-nominal-decl
		(ty-header (name "TupleType"))
		(ty-tuple
			(ty-malformed)
			(ty-lookup (name "U32") (builtin))
			(ty-malformed)))
	(s-nominal-decl
		(ty-header (name "TagType"))
		(ty-tag-union
			(ty-tag-name (name "Some")
				(ty-malformed))
			(ty-tag-name (name "None")))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs)
	(type_decls
		(alias (type "Error")
			(ty-header (name "MyType")))
		(nominal (type "Error")
			(ty-header (name "OtherType")))
		(nominal (type "Error")
			(ty-header (name "ComplexType")))
		(nominal (type "Error")
			(ty-header (name "RecordType")))
		(nominal (type "Error")
			(ty-header (name "FunctionType")))
		(nominal (type "Error")
			(ty-header (name "TupleType")))
		(nominal (type "Error")
			(ty-header (name "TagType"))))
	(expressions))
~~~

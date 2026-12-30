# META
~~~ini
description=An underscore in a declaration's body is reported against a nominal type for nominal and opaque declarations, and against a type alias for aliases.
type=snippet
~~~
# SOURCE
~~~roc
Nominal := [A(_)]

Opaque :: { field : _ }

Applied := [B(List(_))]

Named := [C(_a)]

Alias : [D(_)]
~~~
# EXPECTED
UNDERSCORE IN NOMINAL TYPE - underscore_in_declaration_body.md:1:15:1:16
UNDERSCORE IN NOMINAL TYPE - underscore_in_declaration_body.md:3:21:3:22
UNDERSCORE IN NOMINAL TYPE - underscore_in_declaration_body.md:5:20:5:21
UNDERSCORE IN NOMINAL TYPE - underscore_in_declaration_body.md:5:15:5:19
UNDERSCORE IN NOMINAL TYPE - underscore_in_declaration_body.md:7:13:7:15
UNDECLARED TYPE VARIABLE - underscore_in_declaration_body.md:7:13:7:15
UNDERSCORE IN TYPE ALIAS - underscore_in_declaration_body.md:9:12:9:13
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 1 15) (end 1 16))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_declaration_body.md") (start 1 15) (end 1 16) (annotation error) (line-text "Nominal := [A(_)]"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 3 21) (end 3 22))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_declaration_body.md") (start 3 21) (end 3 22) (annotation error) (line-text "Opaque :: { field : _ }"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 5 20) (end 5 21))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_declaration_body.md") (start 5 20) (end 5 21) (annotation error) (line-text "Applied := [B(List(_))]"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 5 15) (end 5 19))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_declaration_body.md") (start 5 15) (end 5 19) (annotation error) (line-text "Applied := [B(List(_))]"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Underscore In Nominal Type")
		(region (start 7 13) (end 7 15))
		(headline
			(reflow "Underscores are not allowed in nominal type declarations."))
		(document
			(source-region (file "underscore_in_declaration_body.md") (start 7 13) (end 7 15) (annotation error) (line-text "Named := [C(_a)]"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead.")))
	(report
		(severity runtime_error)
		(title "Undeclared Type Variable")
		(region (start 7 13) (end 7 15))
		(headline
			(reflow "The type variable ")
			(annotated code "_a")
			(reflow " is not declared in this scope."))
		(document
			(reflow "Type variables must be introduced in a type annotation before they can be used.")
			(line-break)
			(line-break)
			(source-region (file "underscore_in_declaration_body.md") (start 7 13) (end 7 15) (annotation error) (line-text "Named := [C(_a)]"))))
	(report
		(severity runtime_error)
		(title "Underscore In Type Alias")
		(region (start 9 12) (end 9 13))
		(headline
			(reflow "Underscores are not allowed in type alias declarations."))
		(document
			(source-region (file "underscore_in_declaration_body.md") (start 9 12) (end 9 13) (annotation error) (line-text "Alias : [D(_)]"))
			(line-break)
			(reflow "Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead."))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColonEqual,OpenSquare,UpperIdent,NoSpaceOpenRound,Underscore,CloseRound,CloseSquare,
UpperIdent,OpDoubleColon,OpenCurly,LowerIdent,OpColon,Underscore,CloseCurly,
UpperIdent,OpColonEqual,OpenSquare,UpperIdent,NoSpaceOpenRound,UpperIdent,NoSpaceOpenRound,Underscore,CloseRound,CloseRound,CloseSquare,
UpperIdent,OpColonEqual,OpenSquare,UpperIdent,NoSpaceOpenRound,NamedUnderscore,CloseRound,CloseSquare,
UpperIdent,OpColon,OpenSquare,UpperIdent,NoSpaceOpenRound,Underscore,CloseRound,CloseSquare,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "Nominal")
				(args))
			(ty-tag-union
				(tags
					(ty-apply
						(ty (name "A"))
						(_)))))
		(s-type-decl
			(header (name "Opaque")
				(args))
			(ty-record
				(anno-record-field (name "field")
					(_))))
		(s-type-decl
			(header (name "Applied")
				(args))
			(ty-tag-union
				(tags
					(ty-apply
						(ty (name "B"))
						(ty-apply
							(ty (name "List"))
							(_))))))
		(s-type-decl
			(header (name "Named")
				(args))
			(ty-tag-union
				(tags
					(ty-apply
						(ty (name "C"))
						(underscore-ty-var (raw "_a"))))))
		(s-type-decl
			(header (name "Alias")
				(args))
			(ty-tag-union
				(tags
					(ty-apply
						(ty (name "D"))
						(_)))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(s-nominal-decl
		(ty-header (name "Nominal"))
		(ty-tag-union
			(ty-tag-name (name "A")
				(ty-malformed))))
	(s-nominal-decl
		(ty-header (name "Opaque"))
		(ty-record
			(field (field "field")
				(ty-malformed))))
	(s-nominal-decl
		(ty-header (name "Applied"))
		(ty-tag-union
			(ty-tag-name (name "B")
				(ty-apply (name "List") (builtin)
					(ty-malformed)))))
	(s-nominal-decl
		(ty-header (name "Named"))
		(ty-tag-union
			(ty-tag-name (name "C")
				(ty-malformed))))
	(s-alias-decl
		(ty-header (name "Alias"))
		(ty-tag-union
			(ty-tag-name (name "D")
				(ty-malformed)))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs)
	(type_decls
		(nominal (type "Error")
			(ty-header (name "Nominal")))
		(nominal (type "Error")
			(ty-header (name "Opaque")))
		(nominal (type "Error")
			(ty-header (name "Applied")))
		(nominal (type "Error")
			(ty-header (name "Named")))
		(alias (type "Error")
			(ty-header (name "Alias"))))
	(expressions))
~~~

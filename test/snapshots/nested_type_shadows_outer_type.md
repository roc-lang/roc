# META
~~~ini
description=A nested type named like a type outside its block shadows that type and warns, whichever of the two is declared first
type=file:Shadow.roc
~~~
# SOURCE
~~~roc
Shadow := [].{
    Before := [Outer]

    Block := [].{
        Before := [Inner]
        After := [Inner]
    }

    After := [Outer]
}
~~~
# EXPECTED
TYPE SHADOWED - nested_type_shadows_outer_type.md:5:9:5:26
TYPE SHADOWED - nested_type_shadows_outer_type.md:6:9:6:25
# PROBLEMS
~~~clojure
(reports
	(report
		(severity warning)
		(title "Type Shadowed")
		(region (start 5 9) (end 5 26))
		(headline
			(text "The type ")
			(annotated symbol-unqualified "Before")
			(text " shadows a type from an outer scope."))
		(document
			(reflow "This may make the outer type inaccessible in this scope.")
			(line-break)
			(source-region (file "nested_type_shadows_outer_type.md") (start 5 9) (end 5 26) (annotation warning) (line-text "        Before := [Inner]"))
			(line-break)
			(text "The outer type was declared in ")
			(source-location
				(file "nested_type_shadows_outer_type.md")
				(line 2)
				(column 5))
			(text ".")
			(line-break)
			(source-region (file "nested_type_shadows_outer_type.md") (start 2 5) (end 2 22) (annotation dim) (line-text "    Before := [Outer]"))))
	(report
		(severity warning)
		(title "Type Shadowed")
		(region (start 6 9) (end 6 25))
		(headline
			(text "The type ")
			(annotated symbol-unqualified "After")
			(text " shadows a type from an outer scope."))
		(document
			(reflow "This may make the outer type inaccessible in this scope.")
			(line-break)
			(source-region (file "nested_type_shadows_outer_type.md") (start 6 9) (end 6 25) (annotation warning) (line-text "        After := [Inner]"))
			(line-break)
			(text "The outer type was declared in ")
			(source-location
				(file "nested_type_shadows_outer_type.md")
				(line 9)
				(column 5))
			(text ".")
			(line-break)
			(source-region (file "nested_type_shadows_outer_type.md") (start 9 5) (end 9 21) (annotation dim) (line-text "    After := [Outer]")))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColonEqual,OpenSquare,CloseSquare,Dot,OpenCurly,
UpperIdent,OpColonEqual,OpenSquare,UpperIdent,CloseSquare,
UpperIdent,OpColonEqual,OpenSquare,CloseSquare,Dot,OpenCurly,
UpperIdent,OpColonEqual,OpenSquare,UpperIdent,CloseSquare,
UpperIdent,OpColonEqual,OpenSquare,UpperIdent,CloseSquare,
CloseCurly,
UpperIdent,OpColonEqual,OpenSquare,UpperIdent,CloseSquare,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "Shadow")
				(args))
			(ty-tag-union
				(tags))
			(associated
				(s-type-decl
					(header (name "Before")
						(args))
					(ty-tag-union
						(tags
							(ty (name "Outer")))))
				(s-type-decl
					(header (name "Block")
						(args))
					(ty-tag-union
						(tags))
					(associated
						(s-type-decl
							(header (name "Before")
								(args))
							(ty-tag-union
								(tags
									(ty (name "Inner")))))
						(s-type-decl
							(header (name "After")
								(args))
							(ty-tag-union
								(tags
									(ty (name "Inner")))))))
				(s-type-decl
					(header (name "After")
						(args))
					(ty-tag-union
						(tags
							(ty (name "Outer")))))))))
~~~
# FORMATTED
~~~roc
Shadow := [].{
	Before := [Outer]

	Block := [].{
		Before := [Inner]
		After := [Inner]
	}

	After := [Outer]
}
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(s-nominal-decl
		(ty-header (name "Shadow"))
		(ty-tag-union))
	(s-nominal-decl
		(ty-header (name "Shadow.Before"))
		(ty-tag-union
			(ty-tag-name (name "Outer"))))
	(s-nominal-decl
		(ty-header (name "Shadow.Block"))
		(ty-tag-union))
	(s-nominal-decl
		(ty-header (name "Shadow.Block.Before"))
		(ty-tag-union
			(ty-tag-name (name "Inner"))))
	(s-nominal-decl
		(ty-header (name "Shadow.Block.After"))
		(ty-tag-union
			(ty-tag-name (name "Inner"))))
	(s-nominal-decl
		(ty-header (name "Shadow.After"))
		(ty-tag-union
			(ty-tag-name (name "Outer")))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs)
	(type_decls
		(nominal (type "Shadow")
			(ty-header (name "Shadow")))
		(nominal (type "Shadow.Before")
			(ty-header (name "Shadow.Before")))
		(nominal (type "Shadow.Block")
			(ty-header (name "Shadow.Block")))
		(nominal (type "Shadow.Block.Before")
			(ty-header (name "Shadow.Block.Before")))
		(nominal (type "Shadow.Block.After")
			(ty-header (name "Shadow.Block.After")))
		(nominal (type "Shadow.After")
			(ty-header (name "Shadow.After"))))
	(expressions))
~~~

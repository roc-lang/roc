# META
~~~ini
description=A nominal tag union whose tag list ends with .. is non-exhaustive: matches need a default branch, destructures are refutable, and the default branch is never redundant
type=snippet
~~~
# SOURCE
~~~roc
Origin := [ListMap, IterMap, ListSort, ..]

Hidden :: [
    First(U64),
    Second,
    ..,
]

Single := [Only(U64),..]

missing_default : Origin -> Str
missing_default = |origin| match origin {
    ListMap => "list map"
    IterMap => "iter map"
    ListSort => "list sort"
}

with_default : Origin -> Str
with_default = |origin| match origin {
    ListMap => "list map"
    IterMap => "iter map"
    ListSort => "list sort"
    _ => "other"
}

hidden_count : Hidden -> U64
hidden_count = |hidden| match hidden {
    First(n) => n
    _ => 0
}

unwrap : Single -> U64
unwrap = |single| {
    Only(n) = single
    n
}
~~~
# EXPECTED
NON EXHAUSTIVE MATCH - nominal_non_exhaustive.md:12:28:12:33
NON EXHAUSTIVE DESTRUCTURE - nominal_non_exhaustive.md:34:5:34:12
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Non Exhaustive Match")
		(region (start 12 28) (end 12 33))
		(headline
			(reflow "This match expression doesn't cover all possible cases."))
		(document
			(source-region (file "nominal_non_exhaustive.md") (start 12 28) (end 12 33) (annotation error) (line-text "missing_default = |origin| match origin {"))
			(line-break)
			(reflow "The value being matched on has type:")
			(line-break)
			(text "        ")
			(annotated type "Origin")
			(line-break)
			(line-break)
			(reflow "Missing patterns:")
			(line-break)
			(text "    ")
			(annotation-start code-block)
			(indent 1)
			(text "_")
			(annotation-end)
			(line-break)
			(line-break)
			(annotated type "Origin")
			(reflow " ")
			(reflow "is declared non-exhaustive: its tag list ends with")
			(reflow " ")
			(annotated code "..")
			(reflow ", so it may gain more tags later.")
			(reflow " ")
			(reflow "A match on it needs a branch that handles tags it does not list yet, even when every tag it lists today has a branch.")
			(line-break)
			(line-break)
			(reflow "Hint: Add branches to handle these cases, or use")
			(reflow " ")
			(annotated keyword "_")
			(reflow " ")
			(reflow "to match anything.")))
	(report
		(severity runtime_error)
		(title "Non Exhaustive Destructure")
		(region (start 34 5) (end 34 12))
		(headline
			(reflow "This destructuring pattern doesn't cover all possible cases."))
		(document
			(source-region (file "nominal_non_exhaustive.md") (start 34 5) (end 34 12) (annotation error) (line-text "    Only(n) = single"))
			(line-break)
			(reflow "The value being destructured has type:")
			(line-break)
			(text "        ")
			(annotated type "Single")
			(line-break)
			(line-break)
			(reflow "Missing patterns:")
			(line-break)
			(text "    ")
			(annotation-start code-block)
			(indent 1)
			(text "_")
			(annotation-end)
			(line-break)
			(line-break)
			(annotated type "Single")
			(reflow " ")
			(reflow "is declared non-exhaustive: its tag list ends with")
			(reflow " ")
			(annotated code "..")
			(reflow ", so it may gain more tags later.")
			(reflow " ")
			(reflow "A pattern on it cannot cover every value, even when it names every tag the type lists today.")
			(line-break))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColonEqual,OpenSquare,UpperIdent,Comma,UpperIdent,Comma,UpperIdent,Comma,DoubleDot,CloseSquare,
UpperIdent,OpDoubleColon,OpenSquare,
UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,Comma,
UpperIdent,Comma,
DoubleDot,Comma,
CloseSquare,
UpperIdent,OpColonEqual,OpenSquare,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,Comma,DoubleDot,CloseSquare,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,KwMatch,LowerIdent,OpenCurly,
UpperIdent,OpFatArrow,StringStart,StringPart,StringEnd,
UpperIdent,OpFatArrow,StringStart,StringPart,StringEnd,
UpperIdent,OpFatArrow,StringStart,StringPart,StringEnd,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,KwMatch,LowerIdent,OpenCurly,
UpperIdent,OpFatArrow,StringStart,StringPart,StringEnd,
UpperIdent,OpFatArrow,StringStart,StringPart,StringEnd,
UpperIdent,OpFatArrow,StringStart,StringPart,StringEnd,
Underscore,OpFatArrow,StringStart,StringPart,StringEnd,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,KwMatch,LowerIdent,OpenCurly,
UpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,OpFatArrow,LowerIdent,
Underscore,OpFatArrow,Int,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
UpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,OpAssign,LowerIdent,
LowerIdent,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "Origin")
				(args))
			(ty-tag-union
				(tags
					(ty (name "ListMap"))
					(ty (name "IterMap"))
					(ty (name "ListSort")))
				..))
		(s-type-decl
			(header (name "Hidden")
				(args))
			(ty-tag-union
				(tags
					(ty-apply
						(ty (name "First"))
						(ty (name "U64")))
					(ty (name "Second")))
				..))
		(s-type-decl
			(header (name "Single")
				(args))
			(ty-tag-union
				(tags
					(ty-apply
						(ty (name "Only"))
						(ty (name "U64"))))
				..))
		(s-type-anno (name "missing_default")
			(ty-fn
				(ty (name "Origin"))
				(ty (name "Str"))))
		(s-decl
			(p-ident (raw "missing_default"))
			(e-lambda
				(args
					(p-ident (raw "origin")))
				(e-match
					(e-ident (raw "origin"))
					(branches
						(branch
							(p-tag (raw "ListMap"))
							(e-string
								(e-string-part (raw "list map"))))
						(branch
							(p-tag (raw "IterMap"))
							(e-string
								(e-string-part (raw "iter map"))))
						(branch
							(p-tag (raw "ListSort"))
							(e-string
								(e-string-part (raw "list sort"))))))))
		(s-type-anno (name "with_default")
			(ty-fn
				(ty (name "Origin"))
				(ty (name "Str"))))
		(s-decl
			(p-ident (raw "with_default"))
			(e-lambda
				(args
					(p-ident (raw "origin")))
				(e-match
					(e-ident (raw "origin"))
					(branches
						(branch
							(p-tag (raw "ListMap"))
							(e-string
								(e-string-part (raw "list map"))))
						(branch
							(p-tag (raw "IterMap"))
							(e-string
								(e-string-part (raw "iter map"))))
						(branch
							(p-tag (raw "ListSort"))
							(e-string
								(e-string-part (raw "list sort"))))
						(branch
							(p-underscore)
							(e-string
								(e-string-part (raw "other"))))))))
		(s-type-anno (name "hidden_count")
			(ty-fn
				(ty (name "Hidden"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "hidden_count"))
			(e-lambda
				(args
					(p-ident (raw "hidden")))
				(e-match
					(e-ident (raw "hidden"))
					(branches
						(branch
							(p-tag (raw "First")
								(p-ident (raw "n")))
							(e-ident (raw "n")))
						(branch
							(p-underscore)
							(e-int (raw "0")))))))
		(s-type-anno (name "unwrap")
			(ty-fn
				(ty (name "Single"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "unwrap"))
			(e-lambda
				(args
					(p-ident (raw "single")))
				(e-block
					(statements
						(s-decl
							(p-tag (raw "Only")
								(p-ident (raw "n")))
							(e-ident (raw "single")))
						(e-ident (raw "n"))))))))
~~~
# FORMATTED
~~~roc
Origin := [ListMap, IterMap, ListSort, ..]

Hidden :: [
	First(U64),
	Second,
	..,
]

Single := [Only(U64), ..]

missing_default : Origin -> Str
missing_default = |origin| match origin {
	ListMap => "list map"
	IterMap => "iter map"
	ListSort => "list sort"
}

with_default : Origin -> Str
with_default = |origin| match origin {
	ListMap => "list map"
	IterMap => "iter map"
	ListSort => "list sort"
	_ => "other"
}

hidden_count : Hidden -> U64
hidden_count = |hidden| match hidden {
	First(n) => n
	_ => 0
}

unwrap : Single -> U64
unwrap = |single| {
	Only(n) = single
	n
}
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "missing_default"))
		(e-lambda
			(args
				(p-assign (ident "origin")))
			(e-match
				(match
					(cond
						(e-lookup-local
							(p-assign (ident "origin"))))
					(branches
						(branch
							(patterns
								(pattern (degenerate false)
									(p-applied-tag)))
							(value
								(e-string
									(e-literal (string "list map")))))
						(branch
							(patterns
								(pattern (degenerate false)
									(p-applied-tag)))
							(value
								(e-string
									(e-literal (string "iter map")))))
						(branch
							(patterns
								(pattern (degenerate false)
									(p-applied-tag)))
							(value
								(e-string
									(e-literal (string "list sort")))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Origin") (local))
				(ty-lookup (name "Str") (builtin)))))
	(d-let
		(p-assign (ident "with_default"))
		(e-lambda
			(args
				(p-assign (ident "origin")))
			(e-match
				(match
					(cond
						(e-lookup-local
							(p-assign (ident "origin"))))
					(branches
						(branch
							(patterns
								(pattern (degenerate false)
									(p-applied-tag)))
							(value
								(e-string
									(e-literal (string "list map")))))
						(branch
							(patterns
								(pattern (degenerate false)
									(p-applied-tag)))
							(value
								(e-string
									(e-literal (string "iter map")))))
						(branch
							(patterns
								(pattern (degenerate false)
									(p-applied-tag)))
							(value
								(e-string
									(e-literal (string "list sort")))))
						(branch
							(patterns
								(pattern (degenerate false)
									(p-underscore)))
							(value
								(e-string
									(e-literal (string "other")))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Origin") (local))
				(ty-lookup (name "Str") (builtin)))))
	(d-let
		(p-assign (ident "hidden_count"))
		(e-lambda
			(args
				(p-assign (ident "hidden")))
			(e-match
				(match
					(cond
						(e-lookup-local
							(p-assign (ident "hidden"))))
					(branches
						(branch
							(patterns
								(pattern (degenerate false)
									(p-applied-tag)))
							(value
								(e-lookup-local
									(p-assign (ident "n")))))
						(branch
							(patterns
								(pattern (degenerate false)
									(p-underscore)))
							(value
								(e-num (value "0"))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Hidden") (local))
				(ty-lookup (name "U64") (builtin)))))
	(d-let
		(p-assign (ident "unwrap"))
		(e-lambda
			(args
				(p-assign (ident "single")))
			(e-block
				(s-let
					(p-applied-tag)
					(e-lookup-local
						(p-assign (ident "single"))))
				(e-lookup-local
					(p-assign (ident "n")))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Single") (local))
				(ty-lookup (name "U64") (builtin)))))
	(s-nominal-decl (non-exhaustive true)
		(ty-header (name "Origin"))
		(ty-tag-union
			(ty-tag-name (name "ListMap"))
			(ty-tag-name (name "IterMap"))
			(ty-tag-name (name "ListSort"))))
	(s-nominal-decl (non-exhaustive true)
		(ty-header (name "Hidden"))
		(ty-tag-union
			(ty-tag-name (name "First")
				(ty-lookup (name "U64") (builtin)))
			(ty-tag-name (name "Second"))))
	(s-nominal-decl (non-exhaustive true)
		(ty-header (name "Single"))
		(ty-tag-union
			(ty-tag-name (name "Only")
				(ty-lookup (name "U64") (builtin))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Origin -> Str"))
		(patt (type "Origin -> Str"))
		(patt (type "Hidden -> U64"))
		(patt (type "Single -> U64")))
	(type_decls
		(nominal (type "Origin")
			(ty-header (name "Origin")))
		(nominal (type "Hidden")
			(ty-header (name "Hidden")))
		(nominal (type "Single")
			(ty-header (name "Single"))))
	(expressions
		(expr (type "Origin -> Str"))
		(expr (type "Origin -> Str"))
		(expr (type "Hidden -> U64"))
		(expr (type "Single -> U64"))))
~~~

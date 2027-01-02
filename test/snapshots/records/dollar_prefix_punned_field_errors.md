# META
~~~ini
description=A punned $name record pattern field that would bind a new immutable name is an error suggesting `var $name` or a rename, and match and for patterns keep rejecting var binders
type=snippet
~~~
# SOURCE
~~~roc
immutable = |record| {
	{ $foo } = record
	$foo
}

unused_spelling = |record| {
	{ _$foo, bar } = record
	bar
}

shadows_immutable = |record| {
	$foo = 1
	{ $foo } = record
	$foo
}

across_function = |record| {
	var $foo = 0
	inner = |r| {
		{ $foo } = r
		0
	}
	inner(record) + $foo
}

in_match = |record| match record {
	{ $foo } => $foo
}

var_in_match = |record| match record {
	{ var $foo } => $foo
}

renamed_in_match = |record| match record {
	{ $foo: foo } => foo
}

in_for = |list| {
	var $sum = 0
	for { $x } in list {
		$sum = $sum + 1
	}
	for { $x: x } in list {
		$sum = $sum + x
	}
	$sum
}

{ $top } = { $top: 1 }

unused = |{ var $foo }| 0
~~~
# EXPECTED
FIELD SHORTHAND NEEDS `VAR` - dollar_prefix_punned_field_errors.md:2:4:2:8
NAME NOT IN SCOPE - dollar_prefix_punned_field_errors.md:3:2:3:6
FIELD SHORTHAND NEEDS `VAR` - dollar_prefix_punned_field_errors.md:7:4:7:9
DOLLAR PREFIX WITHOUT `VAR` - dollar_prefix_punned_field_errors.md:12:2:12:6
FIELD SHORTHAND NEEDS `VAR` - dollar_prefix_punned_field_errors.md:13:4:13:8
VAR REASSIGNMENT ERROR - dollar_prefix_punned_field_errors.md:20:5:20:9
VAR IN MATCH PATTERN - dollar_prefix_punned_field_errors.md:27:4:27:8
NAME NOT IN SCOPE - dollar_prefix_punned_field_errors.md:27:14:27:18
VAR IN MATCH PATTERN - dollar_prefix_punned_field_errors.md:31:8:31:12
NAME NOT IN SCOPE - dollar_prefix_punned_field_errors.md:31:18:31:22
VAR IN FOR PATTERN - dollar_prefix_punned_field_errors.md:40:8:40:10
FIELD SHORTHAND NEEDS `VAR` - dollar_prefix_punned_field_errors.md:49:3:49:7
UNUSED VARIABLE - dollar_prefix_punned_field_errors.md:51:17:51:21
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Field Shorthand Needs `var`")
		(region (start 2 4) (end 2 8))
		(headline
			(reflow "This record field shorthand binds ")
			(annotated symbol-unqualified "$foo")
			(reflow " without declaring it with ")
			(annotated keyword "var")
			(reflow "."))
		(document
			(source-region (file "dollar_prefix_punned_field_errors.md") (start 2 4) (end 2 8) (annotation error) (line-text "\t{ $foo } = record"))
			(line-break)
			(reflow "Write ")
			(annotated code "var $foo")
			(reflow " to bind the field to a new ")
			(annotated keyword "var")
			(reflow ", or ")
			(annotated code "$foo: foo")
			(reflow " to bind it to a name without ")
			(annotated code "$")
			(reflow ".")))
	(report
		(severity runtime_error)
		(title "Name Not In Scope")
		(region (start 3 2) (end 3 6))
		(headline
			(reflow "Nothing is named ")
			(annotated symbol-unqualified "$foo")
			(reflow " in this scope."))
		(document
			(reflow "Is it misspelled, or is there an import missing?")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_punned_field_errors.md") (start 3 2) (end 3 6) (annotation error) (line-text "\t$foo"))))
	(report
		(severity runtime_error)
		(title "Field Shorthand Needs `var`")
		(region (start 7 4) (end 7 9))
		(headline
			(reflow "This record field shorthand binds ")
			(annotated symbol-unqualified "_$foo")
			(reflow " without declaring it with ")
			(annotated keyword "var")
			(reflow "."))
		(document
			(source-region (file "dollar_prefix_punned_field_errors.md") (start 7 4) (end 7 9) (annotation error) (line-text "\t{ _$foo, bar } = record"))
			(line-break)
			(reflow "Write ")
			(annotated code "var _$foo")
			(reflow " to bind the field to a new ")
			(annotated keyword "var")
			(reflow ", or ")
			(annotated code "_$foo: _foo")
			(reflow " to bind it to a name without ")
			(annotated code "$")
			(reflow ".")))
	(report
		(severity warning)
		(title "Dollar Prefix Without `var`")
		(region (start 12 2) (end 12 6))
		(headline
			(reflow "The immutable binding ")
			(annotated symbol-unqualified "$foo")
			(reflow " starts with ")
			(annotated code "$")
			(reflow " but is not declared with ")
			(annotated keyword "var")
			(reflow "."))
		(document
			(reflow "Either rename this binding and all of its uses to ")
			(annotated symbol-unqualified "foo")
			(reflow ", or declare it with ")
			(annotated keyword "var")
			(reflow " if it should be mutable.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_punned_field_errors.md") (start 12 2) (end 12 6) (annotation warning) (line-text "\t$foo = 1"))))
	(report
		(severity runtime_error)
		(title "Field Shorthand Needs `var`")
		(region (start 13 4) (end 13 8))
		(headline
			(reflow "This record field shorthand binds ")
			(annotated symbol-unqualified "$foo")
			(reflow " without declaring it with ")
			(annotated keyword "var")
			(reflow "."))
		(document
			(source-region (file "dollar_prefix_punned_field_errors.md") (start 13 4) (end 13 8) (annotation error) (line-text "\t{ $foo } = record"))
			(line-break)
			(reflow "Write ")
			(annotated code "var $foo")
			(reflow " to bind the field to a new ")
			(annotated keyword "var")
			(reflow ", or ")
			(annotated code "$foo: foo")
			(reflow " to bind it to a name without ")
			(annotated code "$")
			(reflow ".")))
	(report
		(severity runtime_error)
		(title "Var Reassignment Error")
		(region (start 20 5) (end 20 9))
		(headline
			(reflow "Cannot reassign a ")
			(annotated keyword "var")
			(reflow " from outside the function where it was declared."))
		(document
			(source-region (file "dollar_prefix_punned_field_errors.md") (start 20 5) (end 20 9) (annotation error) (line-text "\t\t{ $foo } = r"))
			(line-break)
			(reflow "Variables declared with ")
			(annotated keyword "var")
			(reflow " can only be reassigned within the same function scope.")))
	(report
		(severity runtime_error)
		(title "Var In Match Pattern")
		(region (start 27 4) (end 27 8))
		(headline
			(reflow "This match branch pattern binds ")
			(annotated symbol-unqualified "$foo")
			(reflow ", but a pattern here cannot bind a ")
			(annotated keyword "var")
			(reflow "."))
		(document
			(source-region (file "dollar_prefix_punned_field_errors.md") (start 27 4) (end 27 8) (annotation error) (line-text "\t{ $foo } => $foo"))
			(line-break)
			(reflow "Only an assignment with ")
			(annotated code "=")
			(reflow " changes a ")
			(annotated keyword "var")
			(reflow ". Bind a name without ")
			(annotated code "$")
			(reflow " here, and assign it to the ")
			(annotated keyword "var")
			(reflow " with ")
			(annotated code "=")
			(reflow " if it should change.")))
	(report
		(severity runtime_error)
		(title "Name Not In Scope")
		(region (start 27 14) (end 27 18))
		(headline
			(reflow "Nothing is named ")
			(annotated symbol-unqualified "$foo")
			(reflow " in this scope."))
		(document
			(reflow "Is it misspelled, or is there an import missing?")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_punned_field_errors.md") (start 27 14) (end 27 18) (annotation error) (line-text "\t{ $foo } => $foo"))))
	(report
		(severity runtime_error)
		(title "Var In Match Pattern")
		(region (start 31 8) (end 31 12))
		(headline
			(reflow "This match branch pattern binds ")
			(annotated symbol-unqualified "$foo")
			(reflow ", but a pattern here cannot bind a ")
			(annotated keyword "var")
			(reflow "."))
		(document
			(source-region (file "dollar_prefix_punned_field_errors.md") (start 31 8) (end 31 12) (annotation error) (line-text "\t{ var $foo } => $foo"))
			(line-break)
			(reflow "Only an assignment with ")
			(annotated code "=")
			(reflow " changes a ")
			(annotated keyword "var")
			(reflow ". Bind a name without ")
			(annotated code "$")
			(reflow " here, and assign it to the ")
			(annotated keyword "var")
			(reflow " with ")
			(annotated code "=")
			(reflow " if it should change.")))
	(report
		(severity runtime_error)
		(title "Name Not In Scope")
		(region (start 31 18) (end 31 22))
		(headline
			(reflow "Nothing is named ")
			(annotated symbol-unqualified "$foo")
			(reflow " in this scope."))
		(document
			(reflow "Is it misspelled, or is there an import missing?")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_punned_field_errors.md") (start 31 18) (end 31 22) (annotation error) (line-text "\t{ var $foo } => $foo"))))
	(report
		(severity runtime_error)
		(title "Var In For Pattern")
		(region (start 40 8) (end 40 10))
		(headline
			(reflow "This for loop pattern binds ")
			(annotated symbol-unqualified "$x")
			(reflow ", but a pattern here cannot bind a ")
			(annotated keyword "var")
			(reflow "."))
		(document
			(source-region (file "dollar_prefix_punned_field_errors.md") (start 40 8) (end 40 10) (annotation error) (line-text "\tfor { $x } in list {"))
			(line-break)
			(reflow "Only an assignment with ")
			(annotated code "=")
			(reflow " changes a ")
			(annotated keyword "var")
			(reflow ". Bind a name without ")
			(annotated code "$")
			(reflow " here, and assign it to the ")
			(annotated keyword "var")
			(reflow " with ")
			(annotated code "=")
			(reflow " if it should change.")))
	(report
		(severity runtime_error)
		(title "Field Shorthand Needs `var`")
		(region (start 49 3) (end 49 7))
		(headline
			(reflow "This record field shorthand binds ")
			(annotated symbol-unqualified "$top")
			(reflow " without declaring it with ")
			(annotated keyword "var")
			(reflow "."))
		(document
			(source-region (file "dollar_prefix_punned_field_errors.md") (start 49 3) (end 49 7) (annotation error) (line-text "{ $top } = { $top: 1 }"))
			(line-break)
			(reflow "Write ")
			(annotated code "var $top")
			(reflow " to bind the field to a new ")
			(annotated keyword "var")
			(reflow ", or ")
			(annotated code "$top: top")
			(reflow " to bind it to a name without ")
			(annotated code "$")
			(reflow ".")))
	(report
		(severity warning)
		(title "Unused Variable")
		(region (start 51 17) (end 51 21))
		(headline
			(reflow "Variable ")
			(annotated symbol-unqualified "$foo")
			(reflow " is defined here and then never used."))
		(document
			(reflow "If this field's value is intentionally unused, write the field as ")
			(annotated code "$foo: _")
			(reflow ".")
			(line-break)
			(source-region (file "dollar_prefix_punned_field_errors.md") (start 51 17) (end 51 21) (annotation error) (line-text "unused = |{ var $foo }| 0")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
OpenCurly,LowerIdent,CloseCurly,OpAssign,LowerIdent,
LowerIdent,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
OpenCurly,LowerIdent,Comma,LowerIdent,CloseCurly,OpAssign,LowerIdent,
LowerIdent,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
LowerIdent,OpAssign,Int,
OpenCurly,LowerIdent,CloseCurly,OpAssign,LowerIdent,
LowerIdent,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,Int,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
OpenCurly,LowerIdent,CloseCurly,OpAssign,LowerIdent,
Int,
CloseCurly,
LowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,OpPlus,LowerIdent,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,KwMatch,LowerIdent,OpenCurly,
OpenCurly,LowerIdent,CloseCurly,OpFatArrow,LowerIdent,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,KwMatch,LowerIdent,OpenCurly,
OpenCurly,KwVar,LowerIdent,CloseCurly,OpFatArrow,LowerIdent,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,KwMatch,LowerIdent,OpenCurly,
OpenCurly,LowerIdent,OpColon,LowerIdent,CloseCurly,OpFatArrow,LowerIdent,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,Int,
KwFor,OpenCurly,LowerIdent,CloseCurly,KwIn,LowerIdent,OpenCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,Int,
CloseCurly,
KwFor,OpenCurly,LowerIdent,OpColon,LowerIdent,CloseCurly,KwIn,LowerIdent,OpenCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,LowerIdent,
CloseCurly,
LowerIdent,
CloseCurly,
OpenCurly,LowerIdent,CloseCurly,OpAssign,OpenCurly,LowerIdent,OpColon,Int,CloseCurly,
LowerIdent,OpAssign,OpBar,OpenCurly,KwVar,LowerIdent,CloseCurly,OpBar,Int,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "immutable"))
			(e-lambda
				(args
					(p-ident (raw "record")))
				(e-block
					(statements
						(s-decl
							(p-record
								(field (name "$foo") (rest false)))
							(e-ident (raw "record")))
						(e-ident (raw "$foo"))))))
		(s-decl
			(p-ident (raw "unused_spelling"))
			(e-lambda
				(args
					(p-ident (raw "record")))
				(e-block
					(statements
						(s-decl
							(p-record
								(field (name "_$foo") (rest false))
								(field (name "bar") (rest false)))
							(e-ident (raw "record")))
						(e-ident (raw "bar"))))))
		(s-decl
			(p-ident (raw "shadows_immutable"))
			(e-lambda
				(args
					(p-ident (raw "record")))
				(e-block
					(statements
						(s-decl
							(p-ident (raw "$foo"))
							(e-int (raw "1")))
						(s-decl
							(p-record
								(field (name "$foo") (rest false)))
							(e-ident (raw "record")))
						(e-ident (raw "$foo"))))))
		(s-decl
			(p-ident (raw "across_function"))
			(e-lambda
				(args
					(p-ident (raw "record")))
				(e-block
					(statements
						(s-var (name "$foo")
							(e-int (raw "0")))
						(s-decl
							(p-ident (raw "inner"))
							(e-lambda
								(args
									(p-ident (raw "r")))
								(e-block
									(statements
										(s-decl
											(p-record
												(field (name "$foo") (rest false)))
											(e-ident (raw "r")))
										(e-int (raw "0"))))))
						(e-binop (op "+")
							(e-apply
								(e-ident (raw "inner"))
								(e-ident (raw "record")))
							(e-ident (raw "$foo")))))))
		(s-decl
			(p-ident (raw "in_match"))
			(e-lambda
				(args
					(p-ident (raw "record")))
				(e-match
					(e-ident (raw "record"))
					(branches
						(branch
							(p-record
								(field (name "$foo") (rest false)))
							(e-ident (raw "$foo")))))))
		(s-decl
			(p-ident (raw "var_in_match"))
			(e-lambda
				(args
					(p-ident (raw "record")))
				(e-match
					(e-ident (raw "record"))
					(branches
						(branch
							(p-record
								(field (name "$foo") (rest false)
									(p-var-ident (raw "$foo"))))
							(e-ident (raw "$foo")))))))
		(s-decl
			(p-ident (raw "renamed_in_match"))
			(e-lambda
				(args
					(p-ident (raw "record")))
				(e-match
					(e-ident (raw "record"))
					(branches
						(branch
							(p-record
								(field (name "$foo") (rest false)
									(p-ident (raw "foo"))))
							(e-ident (raw "foo")))))))
		(s-decl
			(p-ident (raw "in_for"))
			(e-lambda
				(args
					(p-ident (raw "list")))
				(e-block
					(statements
						(s-var (name "$sum")
							(e-int (raw "0")))
						(s-for
							(p-record
								(field (name "$x") (rest false)))
							(e-ident (raw "list"))
							(e-block
								(statements
									(s-decl
										(p-ident (raw "$sum"))
										(e-binop (op "+")
											(e-ident (raw "$sum"))
											(e-int (raw "1")))))))
						(s-for
							(p-record
								(field (name "$x") (rest false)
									(p-ident (raw "x"))))
							(e-ident (raw "list"))
							(e-block
								(statements
									(s-decl
										(p-ident (raw "$sum"))
										(e-binop (op "+")
											(e-ident (raw "$sum"))
											(e-ident (raw "x")))))))
						(e-ident (raw "$sum"))))))
		(s-decl
			(p-record
				(field (name "$top") (rest false)))
			(e-record
				(field (field "$top")
					(e-int (raw "1")))))
		(s-decl
			(p-ident (raw "unused"))
			(e-lambda
				(args
					(p-record
						(field (name "$foo") (rest false)
							(p-var-ident (raw "$foo")))))
				(e-int (raw "0"))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "immutable"))
		(e-runtime-error (tag "erroneous_value_expr")))
	(d-let
		(p-assign (ident "unused_spelling"))
		(e-runtime-error (tag "erroneous_value_expr")))
	(d-let
		(p-assign (ident "shadows_immutable"))
		(e-runtime-error (tag "erroneous_value_expr")))
	(d-let
		(p-assign (ident "across_function"))
		(e-runtime-error (tag "erroneous_value_expr")))
	(d-let
		(p-assign (ident "in_match"))
		(e-lambda
			(args
				(p-assign (ident "record")))
			(e-runtime-error (tag "erroneous_value_expr"))))
	(d-let
		(p-assign (ident "var_in_match"))
		(e-lambda
			(args
				(p-assign (ident "record")))
			(e-runtime-error (tag "erroneous_value_expr"))))
	(d-let
		(p-assign (ident "renamed_in_match"))
		(e-lambda
			(args
				(p-assign (ident "record")))
			(e-match
				(match
					(cond
						(e-lookup-local
							(p-assign (ident "record"))))
					(branches
						(branch
							(patterns
								(pattern (degenerate false)
									(p-record-destructure
										(destructs
											(record-destruct (label "$foo") (ident "$foo")
												(sub-pattern
													(p-assign (ident "foo"))))))))
							(value
								(e-lookup-local
									(p-assign (ident "foo"))))))))))
	(d-let
		(p-assign (ident "in_for"))
		(e-lambda
			(args
				(p-assign (ident "list")))
			(e-block
				(s-var
					(p-var-assign (ident "$sum"))
					(e-num (value "0")))
				(s-runtime-error (tag "erroneous_value_expr"))
				(s-for
					(p-record-destructure
						(destructs
							(record-destruct (label "$x") (ident "$x")
								(sub-pattern
									(p-assign (ident "x"))))))
					(e-lookup-local
						(p-assign (ident "list")))
					(e-block
						(s-reassign
							(p-var-assign (ident "$sum"))
							(e-dispatch-call (method "plus") (constraint-fn-var 442)
								(receiver
									(e-lookup-local
										(p-var-assign (ident "$sum"))))
								(args
									(e-lookup-local
										(p-assign (ident "x"))))))
						(e-empty_record)))
				(e-lookup-local
					(p-var-assign (ident "$sum"))))))
	(d-let
		invalid-pattern
		(e-runtime-error (tag "erroneous_value_expr")))
	(d-let
		(p-assign (ident "unused"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "$foo") (ident "$foo")
							(sub-pattern
								(p-var-assign (ident "$foo")))))))
			(e-num (value "0")))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "{ $foo: Error } -> _ret"))
		(patt (type "{ _$foo: Error, bar: Error } -> _ret"))
		(patt (type "{ $foo: Error } -> a where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]"))
		(patt (type "{ $foo: Error } -> a where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]), a.plus : a, a -> a]"))
		(patt (type "_arg -> _ret"))
		(patt (type "_arg -> _ret"))
		(patt (type "{ $foo: a } -> a"))
		(patt (type "a -> b where [a.iter : a -> Iter({ $x: b }), b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)]), b.plus : b, b -> b]"))
		(patt (type "{ $foo: _field } -> a where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]")))
	(expressions
		(expr (type "{ $foo: Error } -> _ret"))
		(expr (type "{ _$foo: Error, bar: Error } -> _ret"))
		(expr (type "{ $foo: Error } -> a where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]"))
		(expr (type "{ $foo: Error } -> a where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]), a.plus : a, a -> a]"))
		(expr (type "_arg -> _ret"))
		(expr (type "_arg -> _ret"))
		(expr (type "{ $foo: a } -> a"))
		(expr (type "a -> b where [a.iter : a -> Iter({ $x: b }), b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)]), b.plus : b, b -> b]"))
		(expr (type "Dec"))
		(expr (type "{ $foo: _field } -> a where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]"))))
~~~

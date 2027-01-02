# META
~~~ini
description=Record field names may start with $ or _$ wherever a field is named, and $foo and foo are distinct fields
type=snippet
~~~
# SOURCE
~~~roc
my_record = { $field: "value", field: 1 }

f = |{ $a: a }| a

g : { $b : Str, b : U64 } -> Str
g = |r| r.$b

h : { _$c : Str, d ?: U64, $e ?: U64 } -> Str
h = |r| r._$c

k = |n| {
	var $count = n
	var _$unused = 0
	short = { $count, _$unused }
	updated = { ..my_record, $field: "new" }
	{ _$d: d } = { _$d: 1 }
	(short, updated, my_record.$field, short._$unused, d)
}

m = |r| match r {
	{ $field: v, field: _ } => v
}

ok = |{ value: var $total }| {
	$total = $total + 1
	{ value: $total }
}

opt = |r| r.?$e
~~~
# EXPECTED
UNDERSCORE VARIABLE USED - dollar_prefix_record_fields.md:14:20:14:28
# PROBLEMS
~~~clojure
(reports
	(report
		(severity warning)
		(title "Underscore Variable Used")
		(region (start 14 20) (end 14 28))
		(headline
			(reflow "Variable ")
			(annotated symbol-unqualified "_$unused")
			(reflow " is prefixed with an underscore but is actually used."))
		(document
			(reflow "Variables prefixed with ")
			(annotated symbol-unqualified "_")
			(reflow " are intended to be unused. Remove the underscore prefix: ")
			(annotated symbol-unqualified "$unused")
			(reflow ".")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_record_fields.md") (start 14 20) (end 14 28) (annotation warning) (line-text "\tshort = { $count, _$unused }")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpenCurly,LowerIdent,OpColon,StringStart,StringPart,StringEnd,Comma,LowerIdent,OpColon,Int,CloseCurly,
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,OpColon,LowerIdent,CloseCurly,OpBar,LowerIdent,
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,CloseCurly,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,NoSpaceDotLowerIdent,
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpQuestion,OpColon,UpperIdent,Comma,LowerIdent,OpQuestion,OpColon,UpperIdent,CloseCurly,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,NoSpaceDotLowerIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,LowerIdent,
KwVar,LowerIdent,OpAssign,Int,
LowerIdent,OpAssign,OpenCurly,LowerIdent,Comma,LowerIdent,CloseCurly,
LowerIdent,OpAssign,OpenCurly,DoubleDot,LowerIdent,Comma,LowerIdent,OpColon,StringStart,StringPart,StringEnd,CloseCurly,
OpenCurly,LowerIdent,OpColon,LowerIdent,CloseCurly,OpAssign,OpenCurly,LowerIdent,OpColon,Int,CloseCurly,
OpenRound,LowerIdent,Comma,LowerIdent,Comma,LowerIdent,NoSpaceDotLowerIdent,Comma,LowerIdent,NoSpaceDotLowerIdent,Comma,LowerIdent,CloseRound,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,KwMatch,LowerIdent,OpenCurly,
OpenCurly,LowerIdent,OpColon,LowerIdent,Comma,LowerIdent,OpColon,Underscore,CloseCurly,OpFatArrow,LowerIdent,
CloseCurly,
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,OpColon,KwVar,LowerIdent,CloseCurly,OpBar,OpenCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,Int,
OpenCurly,LowerIdent,OpColon,LowerIdent,CloseCurly,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,NoSpaceDotQuestionLowerIdent,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "my_record"))
			(e-record
				(field (field "$field")
					(e-string
						(e-string-part (raw "value"))))
				(field (field "field")
					(e-int (raw "1")))))
		(s-decl
			(p-ident (raw "f"))
			(e-lambda
				(args
					(p-record
						(field (name "$a") (rest false)
							(p-ident (raw "a")))))
				(e-ident (raw "a"))))
		(s-type-anno (name "g")
			(ty-fn
				(ty-record
					(anno-record-field (name "$b")
						(ty (name "Str")))
					(anno-record-field (name "b")
						(ty (name "U64"))))
				(ty (name "Str"))))
		(s-decl
			(p-ident (raw "g"))
			(e-lambda
				(args
					(p-ident (raw "r")))
				(e-field-access
					(receiver
						(e-ident (raw "r")))
					(segment (mode "required") (field "$b")))))
		(s-type-anno (name "h")
			(ty-fn
				(ty-record
					(anno-record-field (name "_$c")
						(ty (name "Str")))
					(anno-record-field (name "d") (optional true)
						(ty (name "U64")))
					(anno-record-field (name "$e") (optional true)
						(ty (name "U64"))))
				(ty (name "Str"))))
		(s-decl
			(p-ident (raw "h"))
			(e-lambda
				(args
					(p-ident (raw "r")))
				(e-field-access
					(receiver
						(e-ident (raw "r")))
					(segment (mode "required") (field "_$c")))))
		(s-decl
			(p-ident (raw "k"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-block
					(statements
						(s-var (name "$count")
							(e-ident (raw "n")))
						(s-var (name "_$unused")
							(e-int (raw "0")))
						(s-decl
							(p-ident (raw "short"))
							(e-record
								(field (field "$count"))
								(field (field "_$unused"))))
						(s-decl
							(p-ident (raw "updated"))
							(e-record
								(ext
									(e-ident (raw "my_record")))
								(field (field "$field")
									(e-string
										(e-string-part (raw "new"))))))
						(s-decl
							(p-record
								(field (name "_$d") (rest false)
									(p-ident (raw "d"))))
							(e-record
								(field (field "_$d")
									(e-int (raw "1")))))
						(e-tuple
							(e-ident (raw "short"))
							(e-ident (raw "updated"))
							(e-field-access
								(receiver
									(e-ident (raw "my_record")))
								(segment (mode "required") (field "$field")))
							(e-field-access
								(receiver
									(e-ident (raw "short")))
								(segment (mode "required") (field "_$unused")))
							(e-ident (raw "d")))))))
		(s-decl
			(p-ident (raw "m"))
			(e-lambda
				(args
					(p-ident (raw "r")))
				(e-match
					(e-ident (raw "r"))
					(branches
						(branch
							(p-record
								(field (name "$field") (rest false)
									(p-ident (raw "v")))
								(field (name "field") (rest false)
									(p-underscore)))
							(e-ident (raw "v")))))))
		(s-decl
			(p-ident (raw "ok"))
			(e-lambda
				(args
					(p-record
						(field (name "value") (rest false)
							(p-var-ident (raw "$total")))))
				(e-block
					(statements
						(s-decl
							(p-ident (raw "$total"))
							(e-binop (op "+")
								(e-ident (raw "$total"))
								(e-int (raw "1"))))
						(e-record
							(field (field "value")
								(e-ident (raw "$total"))))))))
		(s-decl
			(p-ident (raw "opt"))
			(e-lambda
				(args
					(p-ident (raw "r")))
				(e-field-access
					(receiver
						(e-ident (raw "r")))
					(segment (mode "optional") (field "$e")))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "my_record"))
		(e-record
			(fields
				(field (name "$field")
					(e-string
						(e-literal (string "value"))))
				(field (name "field")
					(e-num (value "1"))))))
	(d-let
		(p-assign (ident "f"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "$a") (ident "$a")
							(sub-pattern
								(p-assign (ident "a")))))))
			(e-lookup-local
				(p-assign (ident "a")))))
	(d-let
		(p-assign (ident "g"))
		(e-lambda
			(args
				(p-assign (ident "r")))
			(e-field-access
				(receiver
					(e-lookup-local
						(p-assign (ident "r"))))
				(segments
					(segment (name "$b") (mode "required")))))
		(annotation
			(ty-fn (effectful false)
				(ty-record
					(field (field "$b")
						(ty-lookup (name "Str") (builtin)))
					(field (field "b")
						(ty-lookup (name "U64") (builtin))))
				(ty-lookup (name "Str") (builtin)))))
	(d-let
		(p-assign (ident "h"))
		(e-lambda
			(args
				(p-assign (ident "r")))
			(e-field-access
				(receiver
					(e-lookup-local
						(p-assign (ident "r"))))
				(segments
					(segment (name "_$c") (mode "required")))))
		(annotation
			(ty-fn (effectful false)
				(ty-record
					(field (field "_$c")
						(ty-lookup (name "Str") (builtin)))
					(field (field "d") (optional true)
						(ty-lookup (name "U64") (builtin)))
					(field (field "$e") (optional true)
						(ty-lookup (name "U64") (builtin))))
				(ty-lookup (name "Str") (builtin)))))
	(d-let
		(p-assign (ident "k"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-block
				(s-var
					(p-var-assign (ident "$count"))
					(e-lookup-local
						(p-assign (ident "n"))))
				(s-var
					(p-var-assign (ident "_$unused"))
					(e-num (value "0")))
				(s-let
					(p-assign (ident "short"))
					(e-record
						(fields
							(field (name "$count")
								(e-lookup-local
									(p-var-assign (ident "$count"))))
							(field (name "_$unused")
								(e-lookup-local
									(p-var-assign (ident "_$unused")))))))
				(s-let
					(p-assign (ident "updated"))
					(e-record
						(ext
							(e-lookup-local
								(p-assign (ident "my_record"))))
						(fields
							(field (name "$field")
								(e-string
									(e-literal (string "new")))))))
				(s-let
					(p-record-destructure
						(destructs
							(record-destruct (label "_$d") (ident "_$d")
								(sub-pattern
									(p-assign (ident "d"))))))
					(e-record
						(fields
							(field (name "_$d")
								(e-num (value "1"))))))
				(e-tuple
					(elems
						(e-lookup-local
							(p-assign (ident "short")))
						(e-lookup-local
							(p-assign (ident "updated")))
						(e-field-access
							(receiver
								(e-lookup-local
									(p-assign (ident "my_record"))))
							(segments
								(segment (name "$field") (mode "required"))))
						(e-field-access
							(receiver
								(e-lookup-local
									(p-assign (ident "short"))))
							(segments
								(segment (name "_$unused") (mode "required"))))
						(e-lookup-local
							(p-assign (ident "d"))))))))
	(d-let
		(p-assign (ident "m"))
		(e-lambda
			(args
				(p-assign (ident "r")))
			(e-match
				(match
					(cond
						(e-lookup-local
							(p-assign (ident "r"))))
					(branches
						(branch
							(patterns
								(pattern (degenerate false)
									(p-record-destructure
										(destructs
											(record-destruct (label "$field") (ident "$field")
												(sub-pattern
													(p-assign (ident "v"))))
											(record-destruct (label "field") (ident "field")
												(sub-pattern
													(p-underscore)))))))
							(value
								(e-lookup-local
									(p-assign (ident "v"))))))))))
	(d-let
		(p-assign (ident "ok"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "value") (ident "value")
							(sub-pattern
								(p-var-assign (ident "$total")))))))
			(e-block
				(s-reassign
					(p-var-assign (ident "$total"))
					(e-dispatch-call (method "plus") (constraint-fn-var 367)
						(receiver
							(e-lookup-local
								(p-var-assign (ident "$total"))))
						(args
							(e-num (value "1")))))
				(e-record
					(fields
						(field (name "value")
							(e-lookup-local
								(p-var-assign (ident "$total")))))))))
	(d-let
		(p-assign (ident "opt"))
		(e-lambda
			(args
				(p-assign (ident "r")))
			(e-field-access
				(receiver
					(e-lookup-local
						(p-assign (ident "r"))))
				(segments
					(segment (name "$e") (mode "optional")))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "{ $field: Str, field: Dec }"))
		(patt (type "{ $a: c } -> c"))
		(patt (type "{ $b: Str, b: U64 } -> Str"))
		(patt (type "{ $e ?: U64, _$c: Str, d ?: U64 } -> Str"))
		(patt (type "c -> ({ $count: c, _$unused: e }, { $field: Str, field: Dec }, Str, e, i) where [e.from_numeral : Numeral -> Try(e, [InvalidNumeral(Str)]), i.from_numeral : Numeral -> Try(i, [InvalidNumeral(Str)])]"))
		(patt (type "{ $field: c, field: _field2 } -> c"))
		(patt (type "{ value: c } -> { value: c } where [c.from_numeral : Numeral -> Try(c, [InvalidNumeral(Str)]), c.plus : c, c -> c]"))
		(patt (type "{ $e ?: c, .. } -> Try(c, [MissingField])")))
	(expressions
		(expr (type "{ $field: Str, field: Dec }"))
		(expr (type "{ $a: c } -> c"))
		(expr (type "{ $b: Str, b: U64 } -> Str"))
		(expr (type "{ $e ?: U64, _$c: Str, d ?: U64 } -> Str"))
		(expr (type "c -> ({ $count: c, _$unused: e }, { $field: Str, field: Dec }, Str, e, i) where [e.from_numeral : Numeral -> Try(e, [InvalidNumeral(Str)]), i.from_numeral : Numeral -> Try(i, [InvalidNumeral(Str)])]"))
		(expr (type "{ $field: c, field: _field2 } -> c"))
		(expr (type "{ value: c } -> { value: c } where [c.from_numeral : Numeral -> Try(c, [InvalidNumeral(Str)]), c.plus : c, c -> c]"))
		(expr (type "{ $e ?: c, .. } -> Try(c, [MissingField])"))))
~~~

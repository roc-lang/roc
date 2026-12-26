# META
~~~ini
description=Record field names spelled like a var ($name or _$name) are one parse error each, wherever a field is named
type=snippet
~~~
# SOURCE
~~~roc
my_record = { $field: "value", ok: 1 }

f = |{ $a }| "y"

g : { $b : Str } -> Str
g = |_| "x"

h : { _$c : Str } -> Str
h = |_| "x"

k = |n| {
	var $count = n
	var _$unused = 0
	short = { $count, _$unused }
	updated = { ..my_record, $field: "new" }
	{ _$d } = { _$d: 1 }
	(short, updated, my_record.$field, short._$unused)
}

m = |r| match r {
	{ $field: v, ok: _ } => v
}

ok = |{ value: var $total }| {
	$total = $total + 1
	{ value: $total }
}
~~~
# EXPECTED
INVALID RECORD FIELD NAME - dollar_prefix_record_fields.md:1:15:1:21
INVALID RECORD FIELD NAME - dollar_prefix_record_fields.md:3:8:3:10
INVALID RECORD FIELD NAME - dollar_prefix_record_fields.md:5:7:5:9
INVALID RECORD FIELD NAME - dollar_prefix_record_fields.md:8:7:8:10
INVALID RECORD FIELD NAME - dollar_prefix_record_fields.md:14:12:14:18
INVALID RECORD FIELD NAME - dollar_prefix_record_fields.md:14:20:14:28
INVALID RECORD FIELD NAME - dollar_prefix_record_fields.md:15:27:15:33
INVALID RECORD FIELD NAME - dollar_prefix_record_fields.md:16:4:16:7
INVALID RECORD FIELD NAME - dollar_prefix_record_fields.md:16:14:16:17
INVALID RECORD FIELD NAME - dollar_prefix_record_fields.md:17:28:17:35
INVALID RECORD FIELD NAME - dollar_prefix_record_fields.md:17:42:17:51
INVALID RECORD FIELD NAME - dollar_prefix_record_fields.md:21:4:21:10
UNDERSCORE VARIABLE USED - dollar_prefix_record_fields.md:14:20:14:28
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 1 15) (end 1 21))
		(headline
			(reflow "Record field names cannot start with `$` or `_$`."))
		(document
			(reflow "Names that start with ")
			(annotated code "$")
			(reflow " or ")
			(annotated code "_$")
			(reflow " are for variables declared with the ")
			(annotated code "var")
			(reflow " keyword, so they cannot be used as record field names. Give the field a name that starts with a lowercase letter instead.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_record_fields.md") (start 1 15) (end 1 21) (annotation error) (line-text "my_record = { $field: \"value\", ok: 1 }"))))
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 3 8) (end 3 10))
		(headline
			(reflow "Record field names cannot start with `$` or `_$`."))
		(document
			(reflow "Names that start with ")
			(annotated code "$")
			(reflow " or ")
			(annotated code "_$")
			(reflow " are for variables declared with the ")
			(annotated code "var")
			(reflow " keyword, so they cannot be used as record field names. Give the field a name that starts with a lowercase letter instead.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_record_fields.md") (start 3 8) (end 3 10) (annotation error) (line-text "f = |{ $a }| \"y\""))))
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 5 7) (end 5 9))
		(headline
			(reflow "Record field names cannot start with `$` or `_$`."))
		(document
			(reflow "Names that start with ")
			(annotated code "$")
			(reflow " or ")
			(annotated code "_$")
			(reflow " are for variables declared with the ")
			(annotated code "var")
			(reflow " keyword, so they cannot be used as record field names. Give the field a name that starts with a lowercase letter instead.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_record_fields.md") (start 5 7) (end 5 9) (annotation error) (line-text "g : { $b : Str } -> Str"))))
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 8 7) (end 8 10))
		(headline
			(reflow "Record field names cannot start with `$` or `_$`."))
		(document
			(reflow "Names that start with ")
			(annotated code "$")
			(reflow " or ")
			(annotated code "_$")
			(reflow " are for variables declared with the ")
			(annotated code "var")
			(reflow " keyword, so they cannot be used as record field names. Give the field a name that starts with a lowercase letter instead.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_record_fields.md") (start 8 7) (end 8 10) (annotation error) (line-text "h : { _$c : Str } -> Str"))))
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 14 12) (end 14 18))
		(headline
			(reflow "Record field names cannot start with `$` or `_$`."))
		(document
			(reflow "Names that start with ")
			(annotated code "$")
			(reflow " or ")
			(annotated code "_$")
			(reflow " are for variables declared with the ")
			(annotated code "var")
			(reflow " keyword, so they cannot be used as record field names. Give the field a name that starts with a lowercase letter instead.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_record_fields.md") (start 14 12) (end 14 18) (annotation error) (line-text "\tshort = { $count, _$unused }"))))
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 14 20) (end 14 28))
		(headline
			(reflow "Record field names cannot start with `$` or `_$`."))
		(document
			(reflow "Names that start with ")
			(annotated code "$")
			(reflow " or ")
			(annotated code "_$")
			(reflow " are for variables declared with the ")
			(annotated code "var")
			(reflow " keyword, so they cannot be used as record field names. Give the field a name that starts with a lowercase letter instead.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_record_fields.md") (start 14 20) (end 14 28) (annotation error) (line-text "\tshort = { $count, _$unused }"))))
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 15 27) (end 15 33))
		(headline
			(reflow "Record field names cannot start with `$` or `_$`."))
		(document
			(reflow "Names that start with ")
			(annotated code "$")
			(reflow " or ")
			(annotated code "_$")
			(reflow " are for variables declared with the ")
			(annotated code "var")
			(reflow " keyword, so they cannot be used as record field names. Give the field a name that starts with a lowercase letter instead.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_record_fields.md") (start 15 27) (end 15 33) (annotation error) (line-text "\tupdated = { ..my_record, $field: \"new\" }"))))
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 16 4) (end 16 7))
		(headline
			(reflow "Record field names cannot start with `$` or `_$`."))
		(document
			(reflow "Names that start with ")
			(annotated code "$")
			(reflow " or ")
			(annotated code "_$")
			(reflow " are for variables declared with the ")
			(annotated code "var")
			(reflow " keyword, so they cannot be used as record field names. Give the field a name that starts with a lowercase letter instead.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_record_fields.md") (start 16 4) (end 16 7) (annotation error) (line-text "\t{ _$d } = { _$d: 1 }"))))
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 16 14) (end 16 17))
		(headline
			(reflow "Record field names cannot start with `$` or `_$`."))
		(document
			(reflow "Names that start with ")
			(annotated code "$")
			(reflow " or ")
			(annotated code "_$")
			(reflow " are for variables declared with the ")
			(annotated code "var")
			(reflow " keyword, so they cannot be used as record field names. Give the field a name that starts with a lowercase letter instead.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_record_fields.md") (start 16 14) (end 16 17) (annotation error) (line-text "\t{ _$d } = { _$d: 1 }"))))
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 17 28) (end 17 35))
		(headline
			(reflow "Record field names cannot start with `$` or `_$`."))
		(document
			(reflow "Names that start with ")
			(annotated code "$")
			(reflow " or ")
			(annotated code "_$")
			(reflow " are for variables declared with the ")
			(annotated code "var")
			(reflow " keyword, so they cannot be used as record field names. Give the field a name that starts with a lowercase letter instead.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_record_fields.md") (start 17 28) (end 17 35) (annotation error) (line-text "\t(short, updated, my_record.$field, short._$unused)"))))
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 17 42) (end 17 51))
		(headline
			(reflow "Record field names cannot start with `$` or `_$`."))
		(document
			(reflow "Names that start with ")
			(annotated code "$")
			(reflow " or ")
			(annotated code "_$")
			(reflow " are for variables declared with the ")
			(annotated code "var")
			(reflow " keyword, so they cannot be used as record field names. Give the field a name that starts with a lowercase letter instead.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_record_fields.md") (start 17 42) (end 17 51) (annotation error) (line-text "\t(short, updated, my_record.$field, short._$unused)"))))
	(report
		(severity runtime_error)
		(title "Invalid Record Field Name")
		(region (start 21 4) (end 21 10))
		(headline
			(reflow "Record field names cannot start with `$` or `_$`."))
		(document
			(reflow "Names that start with ")
			(annotated code "$")
			(reflow " or ")
			(annotated code "_$")
			(reflow " are for variables declared with the ")
			(annotated code "var")
			(reflow " keyword, so they cannot be used as record field names. Give the field a name that starts with a lowercase letter instead.")
			(line-break)
			(line-break)
			(source-region (file "dollar_prefix_record_fields.md") (start 21 4) (end 21 10) (annotation error) (line-text "\t{ $field: v, ok: _ } => v"))))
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
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,CloseCurly,OpBar,StringStart,StringPart,StringEnd,
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,UpperIdent,CloseCurly,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,Underscore,OpBar,StringStart,StringPart,StringEnd,
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,UpperIdent,CloseCurly,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,Underscore,OpBar,StringStart,StringPart,StringEnd,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,LowerIdent,
KwVar,LowerIdent,OpAssign,Int,
LowerIdent,OpAssign,OpenCurly,LowerIdent,Comma,LowerIdent,CloseCurly,
LowerIdent,OpAssign,OpenCurly,DoubleDot,LowerIdent,Comma,LowerIdent,OpColon,StringStart,StringPart,StringEnd,CloseCurly,
OpenCurly,LowerIdent,CloseCurly,OpAssign,OpenCurly,LowerIdent,OpColon,Int,CloseCurly,
OpenRound,LowerIdent,Comma,LowerIdent,Comma,LowerIdent,NoSpaceDotLowerIdent,Comma,LowerIdent,NoSpaceDotLowerIdent,CloseRound,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,KwMatch,LowerIdent,OpenCurly,
OpenCurly,LowerIdent,OpColon,LowerIdent,Comma,LowerIdent,OpColon,Underscore,CloseCurly,OpFatArrow,LowerIdent,
CloseCurly,
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,OpColon,KwVar,LowerIdent,CloseCurly,OpBar,OpenCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,Int,
OpenCurly,LowerIdent,OpColon,LowerIdent,CloseCurly,
CloseCurly,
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
				(field (field "ok")
					(e-int (raw "1")))))
		(s-decl
			(p-ident (raw "f"))
			(e-lambda
				(args
					(p-record
						(field (name "$a") (rest false))))
				(e-string
					(e-string-part (raw "y")))))
		(s-type-anno (name "g")
			(ty-fn
				(ty-record
					(anno-record-field (name "$b")
						(ty (name "Str"))))
				(ty (name "Str"))))
		(s-decl
			(p-ident (raw "g"))
			(e-lambda
				(args
					(p-underscore))
				(e-string
					(e-string-part (raw "x")))))
		(s-type-anno (name "h")
			(ty-fn
				(ty-record
					(anno-record-field (name "_$c")
						(ty (name "Str"))))
				(ty (name "Str"))))
		(s-decl
			(p-ident (raw "h"))
			(e-lambda
				(args
					(p-underscore))
				(e-string
					(e-string-part (raw "x")))))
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
								(field (name "_$d") (rest false)))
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
								(segment (mode "required") (field "_$unused"))))))))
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
								(field (name "ok") (rest false)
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
								(e-ident (raw "$total"))))))))))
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
				(field (name "ok")
					(e-num (value "1"))))))
	(d-let
		(p-assign (ident "f"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "$a") (ident "$a")
							(required
								(p-assign (ident "$a")))))))
			(e-string
				(e-literal (string "y")))))
	(d-let
		(p-assign (ident "g"))
		(e-lambda
			(args
				(p-underscore))
			(e-string
				(e-literal (string "x"))))
		(annotation
			(ty-fn (effectful false)
				(ty-record
					(field (field "$b")
						(ty-lookup (name "Str") (builtin))))
				(ty-lookup (name "Str") (builtin)))))
	(d-let
		(p-assign (ident "h"))
		(e-lambda
			(args
				(p-underscore))
			(e-string
				(e-literal (string "x"))))
		(annotation
			(ty-fn (effectful false)
				(ty-record
					(field (field "_$c")
						(ty-lookup (name "Str") (builtin))))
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
								(required
									(p-assign (ident "_$d"))))))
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
								(segment (name "_$unused") (mode "required")))))))))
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
											(record-destruct (label "ok") (ident "ok")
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
					(e-dispatch-call (method "plus") (constraint-fn-var 358)
						(receiver
							(e-lookup-local
								(p-var-assign (ident "$total"))))
						(args
							(e-num (value "1")))))
				(e-record
					(fields
						(field (name "value")
							(e-lookup-local
								(p-var-assign (ident "$total"))))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "{ $field: Str, ok: Dec }"))
		(patt (type "{ $a: _field } -> a where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]"))
		(patt (type "{ $b: Str } -> Str"))
		(patt (type "{ _$c: Str } -> Str"))
		(patt (type "a -> ({ $count: a, _$unused: b }, { $field: Str, ok: Dec }, Str, b) where [b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)])]"))
		(patt (type "{ $field: a, ok: _field } -> a"))
		(patt (type "{ value: a } -> { value: a } where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]), a.plus : a, a -> a]")))
	(expressions
		(expr (type "{ $field: Str, ok: Dec }"))
		(expr (type "{ $a: _field } -> a where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]"))
		(expr (type "{ $b: Str } -> Str"))
		(expr (type "{ _$c: Str } -> Str"))
		(expr (type "a -> ({ $count: a, _$unused: b }, { $field: Str, ok: Dec }, Str, b) where [b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)])]"))
		(expr (type "{ $field: a, ok: _field } -> a"))
		(expr (type "{ value: a } -> { value: a } where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]), a.plus : a, a -> a]"))))
~~~

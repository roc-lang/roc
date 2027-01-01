# META
~~~ini
description=continue in for and while loops, as a statement and as a match branch, and outside any loop
type=snippet
~~~
# SOURCE
~~~roc
skip_even : List(U64) -> U64
skip_even = |items| {
    var $sum = 0
    for item in items {
        if item % 2 == 0 {
            continue
        }
        $sum = $sum + item
    }
    $sum
}

count_kept : U64 -> U64
count_kept = |limit| {
    var $i = 0
    var $kept = 0
    while $i < limit {
        $i = $i + 1
        match $i % 4 {
            0 => continue
            _ => {}
        }
        $kept = $kept + 1
    }
    $kept
}

outside : U64 -> U64
outside = |n| {
    continue
    n
}
~~~
# EXPECTED
CONTINUE OUTSIDE LOOP - continue_in_loops.md:30:5:30:13
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Continue Outside Loop")
		(region (start 30 5) (end 30 13))
		(headline
			(reflow "The ")
			(annotated code "continue")
			(reflow " statement can only be used inside loops like ")
			(annotated code "while")
			(reflow " or ")
			(annotated code "for")
			(reflow " to skip to the next iteration."))
		(document
			(source-region (file "continue_in_loops.md") (start 30 5) (end 30 13) (annotation error) (line-text "    continue")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,Int,
KwFor,LowerIdent,KwIn,LowerIdent,OpenCurly,
KwIf,LowerIdent,OpPercent,Int,OpEquals,Int,OpenCurly,
KwContinue,
CloseCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,LowerIdent,
CloseCurly,
LowerIdent,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,Int,
KwVar,LowerIdent,OpAssign,Int,
KwWhile,LowerIdent,OpLessThan,LowerIdent,OpenCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,Int,
KwMatch,LowerIdent,OpPercent,Int,OpenCurly,
Int,OpFatArrow,KwContinue,
Underscore,OpFatArrow,OpenCurly,CloseCurly,
CloseCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,Int,
CloseCurly,
LowerIdent,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwContinue,
LowerIdent,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "skip_even")
			(ty-fn
				(ty-apply
					(ty (name "List"))
					(ty (name "U64")))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "skip_even"))
			(e-lambda
				(args
					(p-ident (raw "items")))
				(e-block
					(statements
						(s-var (name "$sum")
							(e-int (raw "0")))
						(s-for
							(p-ident (raw "item"))
							(e-ident (raw "items"))
							(e-block
								(statements
									(e-if-without-else
										(e-binop (op "==")
											(e-binop (op "%")
												(e-ident (raw "item"))
												(e-int (raw "2")))
											(e-int (raw "0")))
										(e-block
											(statements
												(s-continue))))
									(s-decl
										(p-ident (raw "$sum"))
										(e-binop (op "+")
											(e-ident (raw "$sum"))
											(e-ident (raw "item")))))))
						(e-ident (raw "$sum"))))))
		(s-type-anno (name "count_kept")
			(ty-fn
				(ty (name "U64"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "count_kept"))
			(e-lambda
				(args
					(p-ident (raw "limit")))
				(e-block
					(statements
						(s-var (name "$i")
							(e-int (raw "0")))
						(s-var (name "$kept")
							(e-int (raw "0")))
						(s-while
							(e-binop (op "<")
								(e-ident (raw "$i"))
								(e-ident (raw "limit")))
							(e-block
								(statements
									(s-decl
										(p-ident (raw "$i"))
										(e-binop (op "+")
											(e-ident (raw "$i"))
											(e-int (raw "1"))))
									(e-match
										(e-binop (op "%")
											(e-ident (raw "$i"))
											(e-int (raw "4")))
										(branches
											(branch
												(p-int (raw "0"))
												(e-continue))
											(branch
												(p-underscore)
												(e-record))))
									(s-decl
										(p-ident (raw "$kept"))
										(e-binop (op "+")
											(e-ident (raw "$kept"))
											(e-int (raw "1")))))))
						(e-ident (raw "$kept"))))))
		(s-type-anno (name "outside")
			(ty-fn
				(ty (name "U64"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "outside"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-block
					(statements
						(s-continue)
						(e-ident (raw "n"))))))))
~~~
# FORMATTED
~~~roc
skip_even : List(U64) -> U64
skip_even = |items| {
	var $sum = 0
	for item in items {
		if item % 2 == 0 {
			continue
		}
		$sum = $sum + item
	}
	$sum
}

count_kept : U64 -> U64
count_kept = |limit| {
	var $i = 0
	var $kept = 0
	while $i < limit {
		$i = $i + 1
		match $i % 4 {
			0 => continue
			_ => {}
		}
		$kept = $kept + 1
	}
	$kept
}

outside : U64 -> U64
outside = |n| {
	continue
	n
}
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "skip_even"))
		(e-lambda
			(args
				(p-assign (ident "items")))
			(e-block
				(s-var
					(p-var-assign (ident "$sum"))
					(e-num (value "0")))
				(s-for
					(p-assign (ident "item"))
					(e-lookup-local
						(p-assign (ident "items")))
					(e-block
						(s-expr
							(e-if
								(if-branches
									(if-branch
										(e-method-eq (negated "false")
											(lhs
												(e-dispatch-call (method "rem_by") (constraint-fn-var 322)
													(receiver
														(e-lookup-local
															(p-assign (ident "item"))))
													(args
														(e-num (value "2")))))
											(rhs
												(e-num (value "0"))))
										(e-block
											(s-continue)
											(e-empty_record))))
								(if-else
									(e-empty_record))))
						(s-reassign
							(p-var-assign (ident "$sum"))
							(e-dispatch-call (method "plus") (constraint-fn-var 328)
								(receiver
									(e-lookup-local
										(p-var-assign (ident "$sum"))))
								(args
									(e-lookup-local
										(p-assign (ident "item"))))))
						(e-empty_record)))
				(e-lookup-local
					(p-var-assign (ident "$sum")))))
		(annotation
			(ty-fn (effectful false)
				(ty-apply (name "List") (builtin)
					(ty-lookup (name "U64") (builtin)))
				(ty-lookup (name "U64") (builtin)))))
	(d-let
		(p-assign (ident "count_kept"))
		(e-lambda
			(args
				(p-assign (ident "limit")))
			(e-block
				(s-var
					(p-var-assign (ident "$i"))
					(e-num (value "0")))
				(s-var
					(p-var-assign (ident "$kept"))
					(e-num (value "0")))
				(s-while
					(e-dispatch-call (method "is_lt") (constraint-fn-var 334)
						(receiver
							(e-lookup-local
								(p-var-assign (ident "$i"))))
						(args
							(e-lookup-local
								(p-assign (ident "limit")))))
					(e-block
						(s-reassign
							(p-var-assign (ident "$i"))
							(e-dispatch-call (method "plus") (constraint-fn-var 328)
								(receiver
									(e-lookup-local
										(p-var-assign (ident "$i"))))
								(args
									(e-num (value "1")))))
						(s-expr
							(e-match
								(match
									(cond
										(e-dispatch-call (method "rem_by") (constraint-fn-var 322)
											(receiver
												(e-lookup-local
													(p-var-assign (ident "$i"))))
											(args
												(e-num (value "4")))))
									(branches
										(branch
											(patterns
												(pattern (degenerate false)
													(p-num (value "0"))))
											(value
												(e-continue)))
										(branch
											(patterns
												(pattern (degenerate false)
													(p-underscore)))
											(value
												(e-empty_record)))))))
						(s-reassign
							(p-var-assign (ident "$kept"))
							(e-dispatch-call (method "plus") (constraint-fn-var 338)
								(receiver
									(e-lookup-local
										(p-var-assign (ident "$kept"))))
								(args
									(e-num (value "1")))))
						(e-empty_record)))
				(e-lookup-local
					(p-var-assign (ident "$kept")))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin)))))
	(d-let
		(p-assign (ident "outside"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-block
				(s-runtime-error (tag "continue_outside_loop"))
				(e-lookup-local
					(p-assign (ident "n")))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "List(U64) -> U64"))
		(patt (type "U64 -> U64"))
		(patt (type "U64 -> U64")))
	(expressions
		(expr (type "List(U64) -> U64"))
		(expr (type "U64 -> U64"))
		(expr (type "U64 -> U64"))))
~~~

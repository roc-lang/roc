# META
~~~ini
description=Var update calls: the statement form reassigns the method's result, the expression form destructures a pair, a `?` after the call applies inside the desugaring, and a call written as a block's last line is a statement; an unannotated `name = $x->f()` destructures the pair straight into `name`
type=snippet
~~~
# SOURCE
~~~roc
Seed := { state : U64 }.{
	u8 : Seed -> (U8, Seed)
	u8 = |{ state }| ((state % 256).to_u8_wrap(), { state: state + 1 })

	checked_u8 : Seed -> Try((U8, Seed), [Exhausted])
	checked_u8 = |seed| if (seed.state > 100) Err(Exhausted) else Ok(seed.u8())

	skip : Seed, U64 -> Try(Seed, [Exhausted])
	skip = |{ state }, steps| if (state > 100) Err(Exhausted) else Ok({ state: state + steps })
}

collect : List(U64) -> List(U64)
collect = |items| {
	var $kept = []
	for item in items {
		$kept->append(item)
	}
	if List.len($kept) > 2 {
		$kept->drop_first(1)
	}
	$kept
}

draw : Seed -> Try(U8, [Exhausted])
draw = |seed| {
	var $seed = seed
	$seed->skip(3)?
	first = $seed->u8()
	second = $seed->checked_u8()?
	third = $seed->checked_u8() ? |_| Exhausted
	fourth : U8
	fourth = $seed->u8()
	Ok(first + second + third + fourth + $seed->u8())
}
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
UpperIdent,OpColonEqual,OpenCurly,LowerIdent,OpColon,UpperIdent,CloseCurly,Dot,OpenCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,OpenRound,UpperIdent,Comma,UpperIdent,CloseRound,
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,CloseCurly,OpBar,OpenRound,NoSpaceOpenRound,LowerIdent,OpPercent,Int,CloseRound,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,Comma,OpenCurly,LowerIdent,OpColon,LowerIdent,OpPlus,Int,CloseCurly,CloseRound,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,NoSpaceOpenRound,NoSpaceOpenRound,UpperIdent,Comma,UpperIdent,CloseRound,Comma,OpenSquare,UpperIdent,CloseSquare,CloseRound,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,KwIf,OpenRound,LowerIdent,NoSpaceDotLowerIdent,OpGreaterThan,Int,CloseRound,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,KwElse,UpperIdent,NoSpaceOpenRound,LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,CloseRound,
LowerIdent,OpColon,UpperIdent,Comma,UpperIdent,OpArrow,UpperIdent,NoSpaceOpenRound,UpperIdent,Comma,OpenSquare,UpperIdent,CloseSquare,CloseRound,
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,CloseCurly,Comma,LowerIdent,OpBar,KwIf,OpenRound,LowerIdent,OpGreaterThan,Int,CloseRound,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,KwElse,UpperIdent,NoSpaceOpenRound,OpenCurly,LowerIdent,OpColon,LowerIdent,OpPlus,LowerIdent,CloseCurly,CloseRound,
CloseCurly,
LowerIdent,OpColon,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,OpArrow,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,OpenSquare,CloseSquare,
KwFor,LowerIdent,KwIn,LowerIdent,OpenCurly,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,
CloseCurly,
KwIf,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,OpGreaterThan,Int,OpenCurly,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
CloseCurly,
LowerIdent,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,NoSpaceOpenRound,UpperIdent,Comma,OpenSquare,UpperIdent,CloseSquare,CloseRound,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,LowerIdent,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,NoSpaceOpQuestion,
LowerIdent,OpAssign,LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,
LowerIdent,OpAssign,LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,NoSpaceOpQuestion,
LowerIdent,OpAssign,LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,OpQuestion,OpBar,Underscore,OpBar,UpperIdent,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,
UpperIdent,NoSpaceOpenRound,LowerIdent,OpPlus,LowerIdent,OpPlus,LowerIdent,OpPlus,LowerIdent,OpPlus,LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,CloseRound,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "Seed")
				(args))
			(ty-record
				(anno-record-field (name "state")
					(ty (name "U64"))))
			(associated
				(s-type-anno (name "u8")
					(ty-fn
						(ty (name "Seed"))
						(ty-tuple
							(ty (name "U8"))
							(ty (name "Seed")))))
				(s-decl
					(p-ident (raw "u8"))
					(e-lambda
						(args
							(p-record
								(field (name "state") (rest false))))
						(e-tuple
							(e-method-call (method ".to_u8_wrap")
								(receiver
									(e-tuple
										(e-binop (op "%")
											(e-ident (raw "state"))
											(e-int (raw "256")))))
								(args))
							(e-record
								(field (field "state")
									(e-binop (op "+")
										(e-ident (raw "state"))
										(e-int (raw "1"))))))))
				(s-type-anno (name "checked_u8")
					(ty-fn
						(ty (name "Seed"))
						(ty-apply
							(ty (name "Try"))
							(ty-tuple
								(ty (name "U8"))
								(ty (name "Seed")))
							(ty-tag-union
								(tags
									(ty (name "Exhausted")))))))
				(s-decl
					(p-ident (raw "checked_u8"))
					(e-lambda
						(args
							(p-ident (raw "seed")))
						(e-if-then-else
							(e-tuple
								(e-binop (op ">")
									(e-field-access
										(receiver
											(e-ident (raw "seed")))
										(segment (mode "required") (field "state")))
									(e-int (raw "100"))))
							(e-apply
								(e-tag (raw "Err"))
								(e-tag (raw "Exhausted")))
							(e-apply
								(e-tag (raw "Ok"))
								(e-method-call (method ".u8")
									(receiver
										(e-ident (raw "seed")))
									(args))))))
				(s-type-anno (name "skip")
					(ty-fn
						(ty (name "Seed"))
						(ty (name "U64"))
						(ty-apply
							(ty (name "Try"))
							(ty (name "Seed"))
							(ty-tag-union
								(tags
									(ty (name "Exhausted")))))))
				(s-decl
					(p-ident (raw "skip"))
					(e-lambda
						(args
							(p-record
								(field (name "state") (rest false)))
							(p-ident (raw "steps")))
						(e-if-then-else
							(e-tuple
								(e-binop (op ">")
									(e-ident (raw "state"))
									(e-int (raw "100"))))
							(e-apply
								(e-tag (raw "Err"))
								(e-tag (raw "Exhausted")))
							(e-apply
								(e-tag (raw "Ok"))
								(e-record
									(field (field "state")
										(e-binop (op "+")
											(e-ident (raw "state"))
											(e-ident (raw "steps")))))))))))
		(s-type-anno (name "collect")
			(ty-fn
				(ty-apply
					(ty (name "List"))
					(ty (name "U64")))
				(ty-apply
					(ty (name "List"))
					(ty (name "U64")))))
		(s-decl
			(p-ident (raw "collect"))
			(e-lambda
				(args
					(p-ident (raw "items")))
				(e-block
					(statements
						(s-var (name "$kept")
							(e-list))
						(s-for
							(p-ident (raw "item"))
							(e-ident (raw "items"))
							(e-block
								(statements
									(e-var-update-call (method "append")
										(target
											(e-ident (raw "$kept")))
										(args
											(e-ident (raw "item")))))))
						(e-if-without-else
							(e-binop (op ">")
								(e-apply
									(e-ident (raw "List.len"))
									(e-ident (raw "$kept")))
								(e-int (raw "2")))
							(e-block
								(statements
									(e-var-update-call (method "drop_first")
										(target
											(e-ident (raw "$kept")))
										(args
											(e-int (raw "1")))))))
						(e-ident (raw "$kept"))))))
		(s-type-anno (name "draw")
			(ty-fn
				(ty (name "Seed"))
				(ty-apply
					(ty (name "Try"))
					(ty (name "U8"))
					(ty-tag-union
						(tags
							(ty (name "Exhausted")))))))
		(s-decl
			(p-ident (raw "draw"))
			(e-lambda
				(args
					(p-ident (raw "seed")))
				(e-block
					(statements
						(s-var (name "$seed")
							(e-ident (raw "seed")))
						(e-question-suffix
							(e-var-update-call (method "skip")
								(target
									(e-ident (raw "$seed")))
								(args
									(e-int (raw "3")))))
						(s-decl
							(p-ident (raw "first"))
							(e-var-update-call (method "u8")
								(target
									(e-ident (raw "$seed")))
								(args)))
						(s-decl
							(p-ident (raw "second"))
							(e-question-suffix
								(e-var-update-call (method "checked_u8")
									(target
										(e-ident (raw "$seed")))
									(args))))
						(s-decl
							(p-ident (raw "third"))
							(e-binop (op "?")
								(e-var-update-call (method "checked_u8")
									(target
										(e-ident (raw "$seed")))
									(args))
								(e-lambda
									(args
										(p-underscore))
									(e-tag (raw "Exhausted")))))
						(s-type-anno (name "fourth")
							(ty (name "U8")))
						(s-decl
							(p-ident (raw "fourth"))
							(e-var-update-call (method "u8")
								(target
									(e-ident (raw "$seed")))
								(args)))
						(e-apply
							(e-tag (raw "Ok"))
							(e-binop (op "+")
								(e-binop (op "+")
									(e-binop (op "+")
										(e-binop (op "+")
											(e-ident (raw "first"))
											(e-ident (raw "second")))
										(e-ident (raw "third")))
									(e-ident (raw "fourth")))
								(e-var-update-call (method "u8")
									(target
										(e-ident (raw "$seed")))
									(args))))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "var_update_call.Seed.u8"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "state") (ident "state")
							(required
								(p-assign (ident "state")))))))
			(e-tuple
				(elems
					(e-dispatch-call (method "to_u8_wrap") (constraint-fn-var 449)
						(receiver
							(e-dispatch-call (method "rem_by") (constraint-fn-var 447)
								(receiver
									(e-lookup-local
										(p-assign (ident "state"))))
								(args
									(e-num (value "256")))))
						(args))
					(e-record
						(fields
							(field (name "state")
								(e-dispatch-call (method "plus") (constraint-fn-var 452)
									(receiver
										(e-lookup-local
											(p-assign (ident "state"))))
									(args
										(e-num (value "1"))))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Seed") (local))
				(ty-tuple
					(ty-lookup (name "U8") (builtin))
					(ty-lookup (name "Seed") (local))))))
	(d-let
		(p-assign (ident "var_update_call.Seed.checked_u8"))
		(e-lambda
			(args
				(p-assign (ident "seed")))
			(e-if
				(if-branches
					(if-branch
						(e-dispatch-call (method "is_gt") (constraint-fn-var 455)
							(receiver
								(e-field-access
									(receiver
										(e-lookup-local
											(p-assign (ident "seed"))))
									(segments
										(segment (name "state") (mode "required")))))
							(args
								(e-num (value "100"))))
						(e-tag (name "Err")
							(args
								(e-tag (name "Exhausted"))))))
				(if-else
					(e-tag (name "Ok")
						(args
							(e-dispatch-call (method "u8") (constraint-fn-var 458)
								(receiver
									(e-lookup-local
										(p-assign (ident "seed"))))
								(args)))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Seed") (local))
				(ty-apply (name "Try") (builtin)
					(ty-tuple
						(ty-lookup (name "U8") (builtin))
						(ty-lookup (name "Seed") (local)))
					(ty-tag-union
						(ty-tag-name (name "Exhausted")))))))
	(d-let
		(p-assign (ident "var_update_call.Seed.skip"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "state") (ident "state")
							(required
								(p-assign (ident "state"))))))
				(p-assign (ident "steps")))
			(e-if
				(if-branches
					(if-branch
						(e-dispatch-call (method "is_gt") (constraint-fn-var 455)
							(receiver
								(e-lookup-local
									(p-assign (ident "state"))))
							(args
								(e-num (value "100"))))
						(e-tag (name "Err")
							(args
								(e-tag (name "Exhausted"))))))
				(if-else
					(e-tag (name "Ok")
						(args
							(e-record
								(fields
									(field (name "state")
										(e-dispatch-call (method "plus") (constraint-fn-var 452)
											(receiver
												(e-lookup-local
													(p-assign (ident "state"))))
											(args
												(e-lookup-local
													(p-assign (ident "steps")))))))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Seed") (local))
				(ty-lookup (name "U64") (builtin))
				(ty-apply (name "Try") (builtin)
					(ty-lookup (name "Seed") (local))
					(ty-tag-union
						(ty-tag-name (name "Exhausted")))))))
	(d-let
		(p-assign (ident "collect"))
		(e-lambda
			(args
				(p-assign (ident "items")))
			(e-block
				(s-var
					(p-var-assign (ident "$kept"))
					(e-empty_list))
				(s-for
					(p-assign (ident "item"))
					(e-lookup-local
						(p-assign (ident "items")))
					(e-block
						(s-reassign (form "var-update-statement")
							(p-var-assign (ident "$kept"))
							(e-dispatch-call (method "append") (constraint-fn-var 486)
								(receiver
									(e-lookup-local
										(p-var-assign (ident "$kept"))))
								(args
									(e-lookup-local
										(p-assign (ident "item"))))))
						(e-empty_record)))
				(s-expr
					(e-if
						(if-branches
							(if-branch
								(e-dispatch-call (method "is_gt") (constraint-fn-var 455)
									(receiver
										(e-call (constraint-fn-var 499)
											(e-lookup-external
												(builtin))
											(e-lookup-local
												(p-var-assign (ident "$kept")))))
									(args
										(e-num (value "2"))))
								(e-block
									(s-reassign (form "var-update-statement")
										(p-var-assign (ident "$kept"))
										(e-dispatch-call (method "drop_first") (constraint-fn-var 501)
											(receiver
												(e-lookup-local
													(p-var-assign (ident "$kept"))))
											(args
												(e-num (value "1")))))
									(e-empty_record))))
						(if-else
							(e-empty_record))))
				(e-lookup-local
					(p-var-assign (ident "$kept")))))
		(annotation
			(ty-fn (effectful false)
				(ty-apply (name "List") (builtin)
					(ty-lookup (name "U64") (builtin)))
				(ty-apply (name "List") (builtin)
					(ty-lookup (name "U64") (builtin))))))
	(d-let
		(p-assign (ident "draw"))
		(e-lambda
			(args
				(p-assign (ident "seed")))
			(e-block
				(s-var
					(p-var-assign (ident "$seed"))
					(e-lookup-local
						(p-assign (ident "seed"))))
				(s-reassign (form "var-update-statement")
					(p-var-assign (ident "$seed"))
					(e-match
						(match
							(cond
								(e-dispatch-call (method "skip") (constraint-fn-var 511)
									(receiver
										(e-lookup-local
											(p-var-assign (ident "$seed"))))
									(args
										(e-num (value "3")))))
							(branches
								(branch
									(patterns
										(pattern (degenerate false)
											(p-nominal-external (builtin)
												(p-applied-tag))))
									(value
										(e-lookup-local
											(p-assign (ident "#ok")))))
								(branch
									(patterns
										(pattern (degenerate false)
											(p-nominal-external (builtin)
												(p-applied-tag))))
									(value
										(e-return
											(e-nominal-external
												(builtin)
												(e-tag (name "Err")
													(args
														(e-lookup-local
															(p-assign (ident "#err")))))))))))))
				(s-reassign (form "var-update-expression")
					(p-tuple
						(patterns
							(p-assign (ident "first"))
							(p-var-assign (ident "$seed"))))
					(e-dispatch-call (method "u8") (constraint-fn-var 517)
						(receiver
							(e-lookup-local
								(p-var-assign (ident "$seed"))))
						(args)))
				(s-reassign (form "var-update-expression")
					(p-tuple
						(patterns
							(p-assign (ident "second"))
							(p-var-assign (ident "$seed"))))
					(e-match
						(match
							(cond
								(e-dispatch-call (method "checked_u8") (constraint-fn-var 518)
									(receiver
										(e-lookup-local
											(p-var-assign (ident "$seed"))))
									(args)))
							(branches
								(branch
									(patterns
										(pattern (degenerate false)
											(p-nominal-external (builtin)
												(p-applied-tag))))
									(value
										(e-lookup-local
											(p-assign (ident "#ok")))))
								(branch
									(patterns
										(pattern (degenerate false)
											(p-nominal-external (builtin)
												(p-applied-tag))))
									(value
										(e-return
											(e-nominal-external
												(builtin)
												(e-tag (name "Err")
													(args
														(e-lookup-local
															(p-assign (ident "#err")))))))))))))
				(s-reassign (form "var-update-expression")
					(p-tuple
						(patterns
							(p-assign (ident "third"))
							(p-var-assign (ident "$seed"))))
					(e-match
						(match
							(cond
								(e-dispatch-call (method "checked_u8") (constraint-fn-var 524)
									(receiver
										(e-lookup-local
											(p-var-assign (ident "$seed"))))
									(args)))
							(branches
								(branch
									(patterns
										(pattern (degenerate false)
											(p-nominal-external (builtin)
												(p-applied-tag))))
									(value
										(e-lookup-local
											(p-assign (ident "#ok")))))
								(branch
									(patterns
										(pattern (degenerate false)
											(p-nominal-external (builtin)
												(p-applied-tag))))
									(value
										(e-return
											(e-nominal-external
												(builtin)
												(e-tag (name "Err")
													(args
														(e-call (constraint-fn-var 530)
															(e-lambda
																(args
																	(p-underscore))
																(e-tag (name "Exhausted")))
															(e-lookup-local
																(p-assign (ident "#err"))))))))))))))
				(s-let
					(p-assign (ident "fourth"))
					(e-block
						(s-reassign (form "var-update-expression")
							(p-tuple
								(patterns
									(p-assign (ident "#var_update_0"))
									(p-var-assign (ident "$seed"))))
							(e-dispatch-call (method "u8") (constraint-fn-var 532)
								(receiver
									(e-lookup-local
										(p-var-assign (ident "$seed"))))
								(args)))
						(e-lookup-local
							(p-assign (ident "#var_update_0")))))
				(e-tag (name "Ok")
					(args
						(e-dispatch-call (method "plus") (constraint-fn-var 536)
							(receiver
								(e-dispatch-call (method "plus") (constraint-fn-var 536)
									(receiver
										(e-dispatch-call (method "plus") (constraint-fn-var 536)
											(receiver
												(e-dispatch-call (method "plus") (constraint-fn-var 536)
													(receiver
														(e-lookup-local
															(p-assign (ident "first"))))
													(args
														(e-lookup-local
															(p-assign (ident "second"))))))
											(args
												(e-lookup-local
													(p-assign (ident "third"))))))
									(args
										(e-lookup-local
											(p-assign (ident "fourth"))))))
							(args
								(e-block
									(s-reassign (form "var-update-expression")
										(p-tuple
											(patterns
												(p-assign (ident "#var_update_1"))
												(p-var-assign (ident "$seed"))))
										(e-dispatch-call (method "u8") (constraint-fn-var 538)
											(receiver
												(e-lookup-local
													(p-var-assign (ident "$seed"))))
											(args)))
									(e-lookup-local
										(p-assign (ident "#var_update_1"))))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Seed") (local))
				(ty-apply (name "Try") (builtin)
					(ty-lookup (name "U8") (builtin))
					(ty-tag-union
						(ty-tag-name (name "Exhausted")))))))
	(s-nominal-decl
		(ty-header (name "Seed"))
		(ty-record
			(field (field "state")
				(ty-lookup (name "U64") (builtin))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Seed -> (U8, Seed)"))
		(patt (type "Seed -> Try((U8, Seed), [Exhausted])"))
		(patt (type "Seed, U64 -> Try(Seed, [Exhausted])"))
		(patt (type "List(U64) -> List(U64)"))
		(patt (type "Seed -> Try(U8, [Exhausted])")))
	(type_decls
		(nominal (type "Seed")
			(ty-header (name "Seed"))))
	(expressions
		(expr (type "Seed -> (U8, Seed)"))
		(expr (type "Seed -> Try((U8, Seed), [Exhausted])"))
		(expr (type "Seed, U64 -> Try(Seed, [Exhausted])"))
		(expr (type "List(U64) -> List(U64)"))
		(expr (type "Seed -> Try(U8, [Exhausted])"))))
~~~

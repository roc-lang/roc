# META
~~~ini
description=A tag union's parser rejects a payload parser with an error that is not the format's
type=snippet
~~~
# SOURCE
~~~roc
Format := {}.{
	parse_tag_start : Format, Str -> Try({ tag : Str, container : {}, rest : Str }, [Syntax(Str)])
	parse_tag_start = |_, state| Ok({ tag: "Item", container: {}, rest: state })

	parse_tag_payload : Format, {}, Str, U64, U64 -> Try(Str, [Syntax(Str)])
	parse_tag_payload = |_, _, state, _, _| Ok(state)

	parse_tag_end : Format, {}, Str, U64 -> Try(Str, [Syntax(Str)])
	parse_tag_end = |_, _, state, _| Ok(state)

	unknown_tag : Format, {}, Str, Str -> [Syntax(Str)]
	unknown_tag = |_, _, _, _| Syntax("unknown tag")
}

Payload := {}.{
	parser_for : Format -> (Str -> Try({ value : Payload, rest : Str }, [PayloadError(Str)]))
	parser_for = |_| |_| Err(PayloadError("child"))
}

expect {
	Shape : [Item(Payload)]
	parse = Shape.parser_for(Format.{})
	match parse("") {
		Err(PayloadError("child")) => True
		_ => False
	}
}
~~~
# EXPECTED
PARSER ERROR TYPE MISMATCH - parser_format_owned_payload_error_rejected.md:27:10:27:37
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Parser Error Type Mismatch")
		(region (start 22 10) (end 22 37))
		(headline
			(reflow "Every operation in a derived parser must use the same format-owned error type."))
		(document
			(source-region (file "parser_format_owned_payload_error_rejected.md") (start 22 10) (end 22 37) (annotation error) (line-text "\tparse = Shape.parser_for(Format.{})"))
			(line-break)
			(reflow "One operation uses the error type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "[Syntax(Str)]")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "But this parser requires:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "[PayloadError(Str)]")
			(annotation-end)
			(line-break)
			(reflow "Use the format's error type in each parser operation, translating custom domain errors explicitly."))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColonEqual,OpenCurly,CloseCurly,Dot,OpenCurly,
LowerIdent,OpColon,UpperIdent,Comma,UpperIdent,OpArrow,UpperIdent,NoSpaceOpenRound,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,OpenCurly,CloseCurly,Comma,LowerIdent,OpColon,UpperIdent,CloseCurly,Comma,OpenSquare,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,CloseSquare,CloseRound,
LowerIdent,OpAssign,OpBar,Underscore,Comma,LowerIdent,OpBar,UpperIdent,NoSpaceOpenRound,OpenCurly,LowerIdent,OpColon,StringStart,StringPart,StringEnd,Comma,LowerIdent,OpColon,OpenCurly,CloseCurly,Comma,LowerIdent,OpColon,LowerIdent,CloseCurly,CloseRound,
LowerIdent,OpColon,UpperIdent,Comma,OpenCurly,CloseCurly,Comma,UpperIdent,Comma,UpperIdent,Comma,UpperIdent,OpArrow,UpperIdent,NoSpaceOpenRound,UpperIdent,Comma,OpenSquare,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,CloseSquare,CloseRound,
LowerIdent,OpAssign,OpBar,Underscore,Comma,Underscore,Comma,LowerIdent,Comma,Underscore,Comma,Underscore,OpBar,UpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,
LowerIdent,OpColon,UpperIdent,Comma,OpenCurly,CloseCurly,Comma,UpperIdent,Comma,UpperIdent,OpArrow,UpperIdent,NoSpaceOpenRound,UpperIdent,Comma,OpenSquare,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,CloseSquare,CloseRound,
LowerIdent,OpAssign,OpBar,Underscore,Comma,Underscore,Comma,LowerIdent,Comma,Underscore,OpBar,UpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,
LowerIdent,OpColon,UpperIdent,Comma,OpenCurly,CloseCurly,Comma,UpperIdent,Comma,UpperIdent,OpArrow,OpenSquare,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,CloseSquare,
LowerIdent,OpAssign,OpBar,Underscore,Comma,Underscore,Comma,Underscore,Comma,Underscore,OpBar,UpperIdent,NoSpaceOpenRound,StringStart,StringPart,StringEnd,CloseRound,
CloseCurly,
UpperIdent,OpColonEqual,OpenCurly,CloseCurly,Dot,OpenCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,OpenRound,UpperIdent,OpArrow,UpperIdent,NoSpaceOpenRound,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,CloseCurly,Comma,OpenSquare,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,CloseSquare,CloseRound,CloseRound,
LowerIdent,OpAssign,OpBar,Underscore,OpBar,OpBar,Underscore,OpBar,UpperIdent,NoSpaceOpenRound,UpperIdent,NoSpaceOpenRound,StringStart,StringPart,StringEnd,CloseRound,CloseRound,
CloseCurly,
KwExpect,OpenCurly,
UpperIdent,OpColon,OpenSquare,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,CloseSquare,
LowerIdent,OpAssign,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,UpperIdent,Dot,OpenCurly,CloseCurly,CloseRound,
KwMatch,LowerIdent,NoSpaceOpenRound,StringStart,StringPart,StringEnd,CloseRound,OpenCurly,
UpperIdent,NoSpaceOpenRound,UpperIdent,NoSpaceOpenRound,StringStart,StringPart,StringEnd,CloseRound,CloseRound,OpFatArrow,UpperIdent,
Underscore,OpFatArrow,UpperIdent,
CloseCurly,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "Format")
				(args))
			(ty-record)
			(associated
				(s-type-anno (name "parse_tag_start")
					(ty-fn
						(ty (name "Format"))
						(ty (name "Str"))
						(ty-apply
							(ty (name "Try"))
							(ty-record
								(anno-record-field (name "tag")
									(ty (name "Str")))
								(anno-record-field (name "container")
									(ty-record))
								(anno-record-field (name "rest")
									(ty (name "Str"))))
							(ty-tag-union
								(tags
									(ty-apply
										(ty (name "Syntax"))
										(ty (name "Str"))))))))
				(s-decl
					(p-ident (raw "parse_tag_start"))
					(e-lambda
						(args
							(p-underscore)
							(p-ident (raw "state")))
						(e-apply
							(e-tag (raw "Ok"))
							(e-record
								(field (field "tag")
									(e-string
										(e-string-part (raw "Item"))))
								(field (field "container")
									(e-record))
								(field (field "rest")
									(e-ident (raw "state")))))))
				(s-type-anno (name "parse_tag_payload")
					(ty-fn
						(ty (name "Format"))
						(ty-record)
						(ty (name "Str"))
						(ty (name "U64"))
						(ty (name "U64"))
						(ty-apply
							(ty (name "Try"))
							(ty (name "Str"))
							(ty-tag-union
								(tags
									(ty-apply
										(ty (name "Syntax"))
										(ty (name "Str"))))))))
				(s-decl
					(p-ident (raw "parse_tag_payload"))
					(e-lambda
						(args
							(p-underscore)
							(p-underscore)
							(p-ident (raw "state"))
							(p-underscore)
							(p-underscore))
						(e-apply
							(e-tag (raw "Ok"))
							(e-ident (raw "state")))))
				(s-type-anno (name "parse_tag_end")
					(ty-fn
						(ty (name "Format"))
						(ty-record)
						(ty (name "Str"))
						(ty (name "U64"))
						(ty-apply
							(ty (name "Try"))
							(ty (name "Str"))
							(ty-tag-union
								(tags
									(ty-apply
										(ty (name "Syntax"))
										(ty (name "Str"))))))))
				(s-decl
					(p-ident (raw "parse_tag_end"))
					(e-lambda
						(args
							(p-underscore)
							(p-underscore)
							(p-ident (raw "state"))
							(p-underscore))
						(e-apply
							(e-tag (raw "Ok"))
							(e-ident (raw "state")))))
				(s-type-anno (name "unknown_tag")
					(ty-fn
						(ty (name "Format"))
						(ty-record)
						(ty (name "Str"))
						(ty (name "Str"))
						(ty-tag-union
							(tags
								(ty-apply
									(ty (name "Syntax"))
									(ty (name "Str")))))))
				(s-decl
					(p-ident (raw "unknown_tag"))
					(e-lambda
						(args
							(p-underscore)
							(p-underscore)
							(p-underscore)
							(p-underscore))
						(e-apply
							(e-tag (raw "Syntax"))
							(e-string
								(e-string-part (raw "unknown tag"))))))))
		(s-type-decl
			(header (name "Payload")
				(args))
			(ty-record)
			(associated
				(s-type-anno (name "parser_for")
					(ty-fn
						(ty (name "Format"))
						(ty-fn
							(ty (name "Str"))
							(ty-apply
								(ty (name "Try"))
								(ty-record
									(anno-record-field (name "value")
										(ty (name "Payload")))
									(anno-record-field (name "rest")
										(ty (name "Str"))))
								(ty-tag-union
									(tags
										(ty-apply
											(ty (name "PayloadError"))
											(ty (name "Str")))))))))
				(s-decl
					(p-ident (raw "parser_for"))
					(e-lambda
						(args
							(p-underscore))
						(e-lambda
							(args
								(p-underscore))
							(e-apply
								(e-tag (raw "Err"))
								(e-apply
									(e-tag (raw "PayloadError"))
									(e-string
										(e-string-part (raw "child"))))))))))
		(s-expect
			(e-block
				(statements
					(s-type-decl
						(header (name "Shape")
							(args))
						(ty-tag-union
							(tags
								(ty-apply
									(ty (name "Item"))
									(ty (name "Payload"))))))
					(s-decl
						(p-ident (raw "parse"))
						(e-apply
							(e-ident (raw "Shape.parser_for"))
							(e-nominal-record
								(mapper (e-tag (raw "Format")))
								(backing (e-record)))))
					(e-match
						(e-apply
							(e-ident (raw "parse"))
							(e-string
								(e-string-part (raw ""))))
						(branches
							(branch
								(p-tag (raw "Err")
									(p-tag (raw "PayloadError")
										(p-string (raw """)
											(p-string-text (raw "child")))))
								(e-tag (raw "True")))
							(branch
								(p-underscore)
								(e-tag (raw "False"))))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "parser_format_owned_payload_error_rejected.Format.parse_tag_start"))
		(e-lambda
			(args
				(p-underscore)
				(p-assign (ident "state")))
			(e-tag (name "Ok")
				(args
					(e-record
						(fields
							(field (name "tag")
								(e-string
									(e-literal (string "Item"))))
							(field (name "container")
								(e-empty_record))
							(field (name "rest")
								(e-lookup-local
									(p-assign (ident "state")))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Format") (local))
				(ty-lookup (name "Str") (builtin))
				(ty-apply (name "Try") (builtin)
					(ty-record
						(field (field "tag")
							(ty-lookup (name "Str") (builtin)))
						(field (field "container")
							(ty-record))
						(field (field "rest")
							(ty-lookup (name "Str") (builtin))))
					(ty-tag-union
						(ty-tag-name (name "Syntax")
							(ty-lookup (name "Str") (builtin))))))))
	(d-let
		(p-assign (ident "parser_format_owned_payload_error_rejected.Format.parse_tag_payload"))
		(e-lambda
			(args
				(p-underscore)
				(p-underscore)
				(p-assign (ident "state"))
				(p-underscore)
				(p-underscore))
			(e-tag (name "Ok")
				(args
					(e-lookup-local
						(p-assign (ident "state"))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Format") (local))
				(ty-record)
				(ty-lookup (name "Str") (builtin))
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin))
				(ty-apply (name "Try") (builtin)
					(ty-lookup (name "Str") (builtin))
					(ty-tag-union
						(ty-tag-name (name "Syntax")
							(ty-lookup (name "Str") (builtin))))))))
	(d-let
		(p-assign (ident "parser_format_owned_payload_error_rejected.Format.parse_tag_end"))
		(e-lambda
			(args
				(p-underscore)
				(p-underscore)
				(p-assign (ident "state"))
				(p-underscore))
			(e-tag (name "Ok")
				(args
					(e-lookup-local
						(p-assign (ident "state"))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Format") (local))
				(ty-record)
				(ty-lookup (name "Str") (builtin))
				(ty-lookup (name "U64") (builtin))
				(ty-apply (name "Try") (builtin)
					(ty-lookup (name "Str") (builtin))
					(ty-tag-union
						(ty-tag-name (name "Syntax")
							(ty-lookup (name "Str") (builtin))))))))
	(d-let
		(p-assign (ident "parser_format_owned_payload_error_rejected.Format.unknown_tag"))
		(e-lambda
			(args
				(p-underscore)
				(p-underscore)
				(p-underscore)
				(p-underscore))
			(e-tag (name "Syntax")
				(args
					(e-string
						(e-literal (string "unknown tag"))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Format") (local))
				(ty-record)
				(ty-lookup (name "Str") (builtin))
				(ty-lookup (name "Str") (builtin))
				(ty-tag-union
					(ty-tag-name (name "Syntax")
						(ty-lookup (name "Str") (builtin)))))))
	(d-let
		(p-assign (ident "parser_format_owned_payload_error_rejected.Payload.parser_for"))
		(e-lambda
			(args
				(p-underscore))
			(e-lambda
				(args
					(p-underscore))
				(e-tag (name "Err")
					(args
						(e-tag (name "PayloadError")
							(args
								(e-string
									(e-literal (string "child")))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Format") (local))
				(ty-parens
					(ty-fn (effectful false)
						(ty-lookup (name "Str") (builtin))
						(ty-apply (name "Try") (builtin)
							(ty-record
								(field (field "value")
									(ty-lookup (name "Payload") (local)))
								(field (field "rest")
									(ty-lookup (name "Str") (builtin))))
							(ty-tag-union
								(ty-tag-name (name "PayloadError")
									(ty-lookup (name "Str") (builtin))))))))))
	(s-nominal-decl
		(ty-header (name "Format"))
		(ty-record))
	(s-nominal-decl
		(ty-header (name "Payload"))
		(ty-record))
	(s-expect
		(e-block
			(s-var
				(p-var-assign (ident "#expect_slot_0"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(s-var
				(p-var-assign (ident "#expect_slot_1"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(s-var
				(p-var-assign (ident "#expect_slot_2"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(e-if
				(if-branches
					(if-branch
						(e-block
							(s-alias-decl
								(ty-header (name "Shape"))
								(ty-tag-union
									(ty-tag-name (name "Item")
										(ty-lookup (name "Payload") (local)))))
							(s-let
								(p-assign (ident "parse"))
								(e-runtime-error (tag "erroneous_value_expr")
									(e-nominal (nominal "Format")
										(e-empty_record))))
							(e-match
								(match
									(cond
										(e-block
											(s-let
												(p-assign (ident "#expect_value_0"))
												(e-call (constraint-fn-var 428)
													(e-lookup-local
														(p-assign (ident "parse")))
													(e-string
														(e-literal (string "")))))
											(s-reassign
												(p-var-assign (ident "#expect_slot_0"))
												(e-nominal-external
													(builtin)
													(e-tag (name "Ok")
														(args
															(e-lookup-local
																(p-assign (ident "#expect_value_0")))))))
											(e-lookup-local
												(p-assign (ident "#expect_value_0")))))
									(branches
										(branch
											(patterns
												(pattern (degenerate false)
													(p-applied-tag)))
											(value
												(e-block
													(s-reassign
														(p-var-assign (ident "#expect_slot_1"))
														(e-nominal-external
															(builtin)
															(e-tag (name "Ok")
																(args
																	(e-empty_record)))))
													(e-tag (name "True")))))
										(branch
											(patterns
												(pattern (degenerate false)
													(p-underscore)))
											(value
												(e-block
													(s-reassign
														(p-var-assign (ident "#expect_slot_2"))
														(e-nominal-external
															(builtin)
															(e-tag (name "Ok")
																(args
																	(e-empty_record)))))
													(e-tag (name "False")))))))))
						(e-nominal-external
							(builtin)
							(e-tag (name "True")))))
				(if-else
					(e-expect-err (snippet "expect {
	Shape : [Item(Payload)]
	parse = Shape.parser_for(Format.{})
	match parse("") {
		Err(PayloadError("child")) => True
		_ => False
	}
}")
						(e-list
							(elems
								(e-call (constraint-fn-var 455)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_0"))))
								(e-call (constraint-fn-var 458)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_1"))))
								(e-call (constraint-fn-var 462)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_2")))))))))))
	(s-alias-decl
		(ty-header (name "Shape"))
		(ty-tag-union
			(ty-tag-name (name "Item")
				(ty-lookup (name "Payload") (local))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Format, Str -> Try({ container: {}, rest: Str, tag: Str }, [Syntax(Str)])"))
		(patt (type "Format, {}, Str, U64, U64 -> Try(Str, [Syntax(Str)])"))
		(patt (type "Format, {}, Str, U64 -> Try(Str, [Syntax(Str)])"))
		(patt (type "Format, {}, Str, Str -> [Syntax(Str)]"))
		(patt (type "Format -> (Str -> Try({ rest: Str, value: Payload }, [PayloadError(Str)]))")))
	(type_decls
		(nominal (type "Format")
			(ty-header (name "Format")))
		(nominal (type "Payload")
			(ty-header (name "Payload")))
		(alias (type "Shape")
			(ty-header (name "Shape"))))
	(expressions
		(expr (type "Format, Str -> Try({ container: {}, rest: Str, tag: Str }, [Syntax(Str)])"))
		(expr (type "Format, {}, Str, U64, U64 -> Try(Str, [Syntax(Str)])"))
		(expr (type "Format, {}, Str, U64 -> Try(Str, [Syntax(Str)])"))
		(expr (type "Format, {}, Str, Str -> [Syntax(Str)]"))
		(expr (type "Format -> (Str -> Try({ rest: Str, value: Payload }, [PayloadError(Str)]))"))))
~~~

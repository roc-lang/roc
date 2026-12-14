# META
~~~ini
description=A dbg expression or statement over an erroneous operand is retired
type=snippet
~~~
# SOURCE
~~~roc
from_mismatch = dbg Str.concat(1.U8, "x")
from_valueless = dbg valueless
in_block = {
    dbg Str.concat(1.U8, "x")
    {}
}
valueless = ...
~~~
# EXPECTED
TYPE MISMATCH - dbg_of_erroneous_operand.md:1:32:1:36
TYPE MISMATCH - dbg_of_erroneous_operand.md:4:20:4:24
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 1 32) (end 1 36))
		(headline
			(reflow "The")
			(reflow " ")
			(reflow "first")
			(reflow " ")
			(reflow "argument being passed to this function has the wrong type."))
		(document
			(source-region (file "dbg_of_erroneous_operand.md") (start 1 32) (end 1 36) (annotation error) (line-text "from_mismatch = dbg Str.concat(1.U8, \"x\")"))
			(line-break)
			(reflow "This argument has the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "U8")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "But the function needs the")
			(reflow " ")
			(reflow "first")
			(reflow " ")
			(reflow "argument to be:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "Str")
			(annotation-end)
			(line-break)
			(line-break)
			(annotated emphasis "Hint:")
			(reflow " ")
			(reflow "Convert it to a")
			(reflow " ")
			(annotated code "Str")
			(reflow " ")
			(reflow "with")
			(reflow " ")
			(annotated code ".to_str()")
			(reflow ".")))
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 4 20) (end 4 24))
		(headline
			(reflow "The")
			(reflow " ")
			(reflow "first")
			(reflow " ")
			(reflow "argument being passed to this function has the wrong type."))
		(document
			(source-region (file "dbg_of_erroneous_operand.md") (start 4 20) (end 4 24) (annotation error) (line-text "    dbg Str.concat(1.U8, \"x\")"))
			(line-break)
			(reflow "This argument has the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "U8")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "But the function needs the")
			(reflow " ")
			(reflow "first")
			(reflow " ")
			(reflow "argument to be:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "Str")
			(annotation-end)
			(line-break)
			(line-break)
			(annotated emphasis "Hint:")
			(reflow " ")
			(reflow "Convert it to a")
			(reflow " ")
			(annotated code "Str")
			(reflow " ")
			(reflow "with")
			(reflow " ")
			(annotated code ".to_str()")
			(reflow "."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,KwDbg,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,Int,NoSpaceDotUpperIdent,Comma,StringStart,StringPart,StringEnd,CloseRound,
LowerIdent,OpAssign,KwDbg,LowerIdent,
LowerIdent,OpAssign,OpenCurly,
KwDbg,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,Int,NoSpaceDotUpperIdent,Comma,StringStart,StringPart,StringEnd,CloseRound,
OpenCurly,CloseCurly,
CloseCurly,
LowerIdent,OpAssign,TripleDot,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "from_mismatch"))
			(e-dbg
				(e-apply
					(e-ident (raw "Str.concat"))
					(e-typed-int (raw "1") (type "U8"))
					(e-string
						(e-string-part (raw "x"))))))
		(s-decl
			(p-ident (raw "from_valueless"))
			(e-dbg
				(e-ident (raw "valueless"))))
		(s-decl
			(p-ident (raw "in_block"))
			(e-block
				(statements
					(s-dbg
						(e-apply
							(e-ident (raw "Str.concat"))
							(e-typed-int (raw "1") (type "U8"))
							(e-string
								(e-string-part (raw "x")))))
					(e-record))))
		(s-decl
			(p-ident (raw "valueless"))
			(e-ellipsis))))
~~~
# FORMATTED
~~~roc
from_mismatch = dbg Str.concat(1.U8, "x")

from_valueless = dbg valueless

in_block = {
	dbg Str.concat(1.U8, "x")
	{}
}

valueless = ...
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "from_mismatch"))
		(e-runtime-error (tag "erroneous_value_expr")))
	(d-let
		(p-assign (ident "from_valueless"))
		(e-runtime-error (tag "erroneous_value_expr")))
	(d-let
		(p-assign (ident "in_block"))
		(e-block
			(s-runtime-error (tag "erroneous_value_expr"))
			(e-empty_record)))
	(d-let
		(p-assign (ident "valueless"))
		(e-not-implemented)))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Error"))
		(patt (type "Error"))
		(patt (type "{}"))
		(patt (type "_a")))
	(expressions
		(expr (type "Error"))
		(expr (type "Error"))
		(expr (type "{}"))
		(expr (type "_a"))))
~~~

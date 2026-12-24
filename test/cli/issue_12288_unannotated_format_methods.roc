# https://github.com/roc-lang/roc/issues/12288
# Unannotated format methods are called by generated record and tag union
# parsers.
F := [F].{
	parse_record_start = |_, _| crash ""
	skip_record_field = |_, _| crash ""
	parse_record_field = |_, _, _| crash ""
	parse_record_after_field = |_, _| crash ""
	parse_str = |_, _| crash ""
	missing_field = |_, _| crash ""
	rename_field = |_, name| name
	parse_tag_start = |_, _| crash ""
	parse_tag_payload = |_, _, _, _, _| crash ""
	parse_tag_end = |_, _, _, _| crash ""
	unknown_tag = |_, _, _, _| crash ""
}

R : { a : Str }

T : [A, B]

expect {
	_ = R.parser_for(F.F)
	Bool.True
}

expect {
	_ = T.parser_for(F.F)
	Bool.True
}

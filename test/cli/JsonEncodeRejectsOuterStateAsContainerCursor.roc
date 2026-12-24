JsonEncodeRejectsOuterStateAsContainerCursor :: [].{}

BrokenRecord := { value : Str }.{
	encoder_for : _
	encoder_for = |encoding| |record, outer_state| {
		started = Json.encode_record_start(encoding, outer_state, 1)?
		field = Json.encode_record_field(encoding, outer_state, started.rest, "value")?
		written = Json.encode_str(encoding, record.value, field.rest)?
		Json.encode_record_end(encoding, field.container, written)
	}
}

encoded = Json.to_str_try(BrokenRecord.{ value: "safe" })

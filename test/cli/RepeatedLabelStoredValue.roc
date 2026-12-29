## Values evaluated at compile time and read where one more tag is allowed,
## twice, with a different payload type for that tag each time.
RepeatedLabelStoredValue := {}

text : [Ok(Str), Err(Str), Extra(Str)] -> Str
text = |v| match v {
	Ok(s) => "ok ${s}"
	Err(e) => "err ${e}"
	Extra(x) => "extra ${x}"
}

number : [Ok(Str), Err(Str), Extra(U64)] -> Str
number = |v| match v {
	Ok(s) => "ok ${s}"
	Err(e) => "err ${e}"
	Extra(x) => "extra ${x.to_str()}"
}

always : a -> (b -> a)
always = |x| |_| x

always_field = |r| |_| r.s

# A tag inside a stored record.
Holder := { v : [Ok(Str), Err(Str)] }

holder : Holder
holder = { v: Err("a stored error long enough to be allocated") }

holder_text : Holder -> [Ok(Str), Err(Str), Extra(Str)]
holder_text = |h| h.v

holder_number : Holder -> [Ok(Str), Err(Str), Extra(U64)]
holder_number = |h| h.v

expect "${text(holder_text(holder))}, ${number(holder_number(holder))}" == "err a stored error long enough to be allocated, err a stored error long enough to be allocated"

# A tag a stored function captures, alone and inside a record.
FnHolder := { f : U64 -> [Ok(Str), Err(Str)] }

fn_holder : FnHolder
fn_holder = { f: always(Err("captured")) }

fn_field_holder : FnHolder
fn_field_holder = { f: always_field({ s: Err("field") }) }

fn_text : FnHolder -> [Ok(Str), Err(Str), Extra(Str)]
fn_text = |h| (h.f)(1)

fn_number : FnHolder -> [Ok(Str), Err(Str), Extra(U64)]
fn_number = |h| (h.f)(1)

expect "${text(fn_text(fn_holder))}, ${number(fn_number(fn_holder))}" == "err captured, err captured"

expect "${text(fn_text(fn_field_holder))}, ${number(fn_number(fn_field_holder))}" == "err field, err field"

# Stored values that hold the repeated tag itself, one at each payload type.
TextHolder := { v : [Ok(Str), Err(Str), Extra(Str)] }

NumberHolder := { v : [Ok(Str), Err(Str), Extra(U64)] }

text_holder : TextHolder
text_holder = { v: Extra("word") }

number_holder : NumberHolder
number_holder = { v: Extra(7) }

expect "${text(text_holder.v)}, ${number(number_holder.v)}, ${text(holder_text(holder))}, ${number(holder_number(holder))}" == "extra word, extra 7, err a stored error long enough to be allocated, err a stored error long enough to be allocated"

# A list of them.
ListHolder := { items : List([Ok(Str), Err(Str)]) }

list_holder : ListHolder
list_holder = { items: [Ok("a"), Err("b"), Ok("c")] }

widen_text : [Ok(Str), Err(Str)] -> [Ok(Str), Err(Str), Extra(Str)]
widen_text = |v| v

widen_number : [Ok(Str), Err(Str)] -> [Ok(Str), Err(Str), Extra(U64)]
widen_number = |v| v

expect list_holder.items.map(widen_text).map(text) == ["ok a", "err b", "ok c"]

expect list_holder.items.map(widen_number).map(number) == ["ok a", "err b", "ok c"]

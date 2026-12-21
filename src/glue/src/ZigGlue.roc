## A glue script for generating a Zig source file with hosted function bindings.
app [make_glue] { pf: platform glue }

import pf.Types
import pf.File
import pf.RecordFieldInfo
import pf.TypeRepr
import pf.AbiLayout
import pf.AbiFieldLayout
import pf.AbiTagLayout
import pf.AbiWidth
import pf.ArgShape
import pf.GlueInput
import pf.FunctionSignature
import pf.HostedFunctionInfo
import pf.TypeNamePlan
import pf.RecordRepr
import pf.TagUnionRepr
import pf.RecordField
import pf.TagVariant
import pf.ProvidesEntry
import pf.TypeInfo
import pf.TypeTable
import pf.RocName

make_glue : List(Types) -> Try(List(File), Str)
make_glue = |types_list| {
	input = GlueInput.from_types(types_list)
	type_table = TypeTable.from_list(input.types)
	symbols = TypeNamePlan.platform_symbols(input.hosted_functions, input.provides_entries)
	undeclarable_symbol_zig(symbols)?
	renamed_roots = renamed_roots_zig(input.hosted_functions, input.provides_entries, type_table, symbols)?
	duplicate_names = duplicate_type_names(input.hosted_functions, type_table, symbols, renamed_roots)?
	zig_content = generate_zig_file(input.hosted_functions, type_table, input.provides_entries, duplicate_names)

	Ok([{ name: "roc_platform_abi.zig", content: zig_content }])
}

# =============================================================================
# TypeRepr-based Type Mapping
# =============================================================================

## Roc names emitted under id-derived names. For host types these are the
## named multi-variant tag unions and named records whose name appears in the
## type table with different shapes, and those whose declarations would
## collide with another declaration in the generated file; they take
## shape-derived names. `renamed_roots` are the hosted functions and provided
## entries that take index-derived names. The result is computed once per glue
## run and reused while rendering names.
duplicate_type_names : List(HostedFunctionInfo), TypeTable, List(Str), List(Str) -> Try(List(Str), Str)
duplicate_type_names = |hosted_functions, type_table, symbols, renamed_roots|
	TypeNamePlan.disambiguated(
		List.concat(reserved_type_names_zig(hosted_functions, type_table, renamed_roots), symbols),
		List.concat(renamed_roots, List.concat(type_table.duplicate_tag_union_names(), type_table.duplicate_record_names())),
		|renamed| declared_types_zig(type_table, renamed),
	)

## Return the default Zig type name for a multi-variant tag union.
##
## Generic tag unions used heavily by hosted functions can appear many times in
## the type table with different payload layouts. Zig needs a distinct concrete
## type for each layout.
default_tag_union_struct_name : TypeTable, List(Str), U64, TagUnionRepr -> Str
default_tag_union_struct_name = |type_table, duplicate_names, type_id, tu| {
	Str.concat(name_to_struct_name(tu.name), type_table.shape_suffix(duplicate_names, tu.name, type_id))
}

## Return the emitted Zig type name for a named record. Two instantiations of
## one generic nominal share a Roc name and are different host types, so each
## shape gets its own name.
record_struct_name : TypeTable, List(Str), U64, RecordRepr -> Str
record_struct_name = |type_table, duplicate_names, type_id, rec|
	Str.concat(name_to_struct_name(rec.name), type_table.shape_suffix(duplicate_names, rec.name, type_id))

## Return the emitted Zig type name for a multi-variant tag union.
tag_union_struct_name : TypeTable, TypeNamePlan.PreferredNames, List(Str), U64, TagUnionRepr -> Str
tag_union_struct_name = |type_table, preferred_names, duplicate_names, type_id, tu| {
	preferred = preferred_names.lookup(type_id)
	if preferred.found {
		preferred.name
	} else {
		default_tag_union_struct_name(type_table, duplicate_names, type_id, tu)
	}
}

hosted_module_name_to_struct_name : Str -> Str
hosted_module_name_to_struct_name = |name|
	match List.first(Str.split_on(name, ".")) {
		Ok(module_name) => name_to_struct_name(module_name)
		Err(_) => {
			crash "glue invariant violated: module name split produced no segments"
		}
	}

## Type names the runtime support in every generated file declares, at the top
## level or in a nested scope. Zig rejects a nested declaration, parameter, or
## local that shares its name with a top-level one, so a host type declared
## under any of them would not compile.
runtime_type_names_zig : List(Str)
runtime_type_names_zig = [
	"DefaultAllocators",
	"DefaultHandlers",
	"ItemRelease",
	"ListType",
	"PayloadRelease",
	"PayloadType",
	"RocBox",
	"RocBoxPayloadDecref",
	"RocBoxRelease",
	"RocBoxSpineRelease",
	"RocDec",
	"RocEnv",
	"RocErasedCallable",
	"RocErasedCallableFn",
	"RocErasedCallableOnDrop",
	"RocErasedCallablePayload",
	"RocErasedCallableRelease",
	"RocHeldList",
	"RocHost",
	"RocI16x8",
	"RocI32x4",
	"RocI64x2",
	"RocI8x16",
	"RocIo",
	"RocList",
	"RocListRelease",
	"RocListSpineRelease",
	"RocListWith",
	"RocNoopRelease",
	"RocOpaqueList",
	"RocStr",
	"RocStrRelease",
	"RocU16x8",
	"RocU32x4",
	"RocU64x2",
	"RocU8x16",
	"Self",
	"T",
	"VTable",
	"ValueType",
]

## Names the generated file declares whatever the type table's own types are
## named: the runtime support's, which include the functions a refcount helper
## named after a type could be mistaken for, and each hosted function's
## argument and result types.
reserved_type_names_zig : List(HostedFunctionInfo), TypeTable, List(Str) -> List(Str)
reserved_type_names_zig = |hosted_functions, type_table, renamed| {
	arg_shape = ArgShape.from_table(type_table)
	var $names = List.concat(runtime_type_names_zig, runtime_value_names_zig)

	for func in hosted_functions {
		$names = List.concat($names, hosted_type_names_zig(arg_shape, renamed, func))
	}

	$names
}

## Names other than type names that the generated file declares whatever the
## platform holds: the runtime support's top-level functions, constants, and
## imports, and every parameter, local, capture, and unqualified nested
## declaration in the file. The file declares each platform symbol at the top
## level under the symbol's own name, and Zig rejects a top-level name that any
## of these shares.
runtime_value_names_zig : List(Str)
runtime_value_names_zig = [
	"align_enum",
	"alignment",
	"alloc_addr",
	"alloc_align",
	"alloc_alignment",
	"alloc_ptr",
	"allocate",
	"allocateBox",
	"allocation_too_large_message",
	"allocator",
	"amount",
	"base",
	"base_ptr",
	"boxDataPtr",
	"boxRefcountPtr",
	"builtin",
	"bytes",
	"callable",
	"callable_fn_ptr",
	"callback",
	"capacity_or_alloc_ptr",
	"capture_size",
	"checkedAllocationSize",
	"copy_size",
	"count",
	"crashAllocationTooLarge",
	"data",
	"data_addr",
	"data_ptr",
	"decrefBox",
	"decrefBoxWith",
	"decrefErasedCallable",
	"dest",
	"dropErasedCallablePayload",
	"element_size",
	"elements_ptr",
	"elements_refcounted",
	"empty",
	"env",
	"extra_bytes",
	"freeBoxAllocation",
	"freeBoxWith",
	"freestanding",
	"freestandingOnFatal",
	"freestandingWriteStderr",
	"freestanding_vtable",
	"header_bytes",
	"increfBox",
	"increfErasedCallable",
	"isUniqueBox",
	"item",
	"len",
	"length",
	"list",
	"makeRocHost",
	"max_collection_size",
	"min_alignment",
	"native",
	"nativeOnFatal",
	"nativeWriteStderr",
	"native_vtable",
	"new_base_ptr",
	"new_length",
	"new_size_ptr",
	"new_total_size",
	"new_user_ptr",
	"old_base_ptr",
	"old_size_ptr",
	"old_total_size",
	"old_user_data_size",
	"old_user_ptr",
	"on_drop",
	"payload",
	"payload_alignment",
	"payload_contains_refcounted",
	"payload_decref",
	"payload_size",
	"prev",
	"ptr",
	"ptr_width",
	"rc",
	"releasePayload",
	"required_space",
	"result",
	"retainListAllocation",
	"rocAlignOf",
	"rocErasedCallableAllocate",
	"rocErasedCallableCapturePtr",
	"rocErasedCallablePayloadPtr",
	"rocErasedCallablePayloadSize",
	"rocHostRoot",
	"rocHostedOutsideZig",
	"rocReleasePolicy",
	"roc_erased_callable_capture_alignment",
	"roc_erased_callable_capture_offset",
	"roc_erased_callable_payload_alignment",
	"roc_host",
	"seamless_slice_tag",
	"self",
	"size_ptr",
	"size_storage_bytes",
	"slice",
	"small_str_bit",
	"small_string_size",
	"src",
	"std",
	"total",
	"total_size",
	"value",
	"zig_misplaces_arm32_args",
]

## Words Zig keeps for itself, which cannot name a declaration: its keywords,
## its literals, and its primitive types other than the sized integers.
keywords_zig : List(Str)
keywords_zig = [
	"addrspace",
	"align",
	"allowzero",
	"and",
	"anyerror",
	"anyframe",
	"anyopaque",
	"anytype",
	"asm",
	"bool",
	"break",
	"c_char",
	"c_int",
	"c_long",
	"c_longdouble",
	"c_longlong",
	"c_short",
	"c_uint",
	"c_ulong",
	"c_ulonglong",
	"c_ushort",
	"callconv",
	"catch",
	"comptime",
	"comptime_float",
	"comptime_int",
	"const",
	"continue",
	"defer",
	"else",
	"enum",
	"errdefer",
	"error",
	"export",
	"extern",
	"f128",
	"f16",
	"f32",
	"f64",
	"f80",
	"false",
	"fn",
	"for",
	"if",
	"inline",
	"isize",
	"linksection",
	"noalias",
	"noinline",
	"noreturn",
	"nosuspend",
	"null",
	"opaque",
	"or",
	"orelse",
	"packed",
	"pub",
	"resume",
	"return",
	"struct",
	"suspend",
	"switch",
	"test",
	"threadlocal",
	"true",
	"try",
	"type",
	"undefined",
	"union",
	"unreachable",
	"usize",
	"var",
	"void",
	"volatile",
	"while",
]

## True for the names of Zig's sized integer types: `u` or `i` and a bit count.
is_sized_integer_name_zig : Str -> Bool
is_sized_integer_name_zig = |name| {
	bytes = Str.to_utf8(name)
	match List.first(bytes) {
		Ok(first) => (first == 'u' or first == 'i') and List.len(bytes) > 1 and List.all(List.drop_first(bytes, 1), |byte| byte >= '0' and byte <= '9')
		Err(_) => Bool.False
	}
}

## An error when the generated file cannot declare one of the platform's
## symbols under its own name: the name is a keyword or a primitive type,
## belongs to the runtime support, or belongs to a family of helper names the
## file derives from type ids and list item types.
undeclarable_symbol_zig : List(Str) -> Try({}, Str)
undeclarable_symbol_zig = |symbols| {
	fixed_names = List.concat(runtime_type_names_zig, List.concat(runtime_value_names_zig, keywords_zig))
	TypeNamePlan.undeclarable_symbol(symbols, fixed_names)?

	for symbol in symbols {
		is_helper = Str.starts_with(symbol, "decrefBoxPayloadType") or Str.starts_with(symbol, "decrefListOf")
		if is_helper or is_sized_integer_name_zig(symbol) {
			return Err(TypeNamePlan.symbol_error(symbol))
		}
	}

	Ok({})
}

## The name a hosted function's argument and result types, and the aliases of
## the types it reaches, are derived from.
hosted_struct_name_zig : List(Str), HostedFunctionInfo -> Str
hosted_struct_name_zig = |renamed, func|
	Str.concat(name_to_struct_name(func.name), TypeNamePlan.index_suffix(renamed, func.name, func.index, "Hosted"))

## The name the aliases of the types a provided entry reaches are derived
## from. `position` is the entry's place in the platform's provides list.
provided_struct_name_zig : List(Str), ProvidesEntry, U64 -> Str
provided_struct_name_zig = |renamed, entry, position|
	Str.concat(name_to_struct_name(entry.name), TypeNamePlan.index_suffix(renamed, entry.name, position, "Provided"))

## The argument and result types the generated file declares for a hosted
## function.
hosted_type_names_zig : ArgShape, List(Str), HostedFunctionInfo -> List(Str)
hosted_type_names_zig = |arg_shape, renamed, func| {
	struct_name = hosted_struct_name_zig(renamed, func)

	ret_names = match arg_shape.record_lookup(func.ret_type_id) {
		ArgRecordFound(_) => ["${struct_name}RetRecord"]
		ArgNotRecord => []
	}

	match arg_shape.hosted_args(func) {
		NoMeaningfulArgs => ret_names
		SingleRecordArg(_) => ret_names.append("${struct_name}Args")
		PositionalArgs(_) => ret_names.append("${struct_name}Args")
	}
}

## What the generated file derives from the name of each hosted function and
## each provided entry when the Roc names in `renamed` take index-derived
## names: the base its aliases are named from, which is not itself declared
## and so is compared only with other bases, and a hosted function's argument
## and result types.
declared_roots_zig : List(HostedFunctionInfo), List(ProvidesEntry), TypeTable, List(Str) -> List(TypeNamePlan.Declared)
declared_roots_zig = |hosted_functions, provides_list, type_table, renamed| {
	arg_shape = ArgShape.from_table(type_table)
	var $declared = []

	for func in hosted_functions {
		$declared = $declared.append({
			roc_name: func.name,
			id: func.index * 2,
			names: hosted_type_names_zig(arg_shape, renamed, func).append("base ${hosted_struct_name_zig(renamed, func)}"),
		})
	}

	var $position = 0
	for entry in provides_list {
		$declared = $declared.append({
			roc_name: entry.name,
			id: $position * 2 + 1,
			names: ["base ${provided_struct_name_zig(renamed, entry, $position)}"],
		})
		$position = $position + 1
	}

	$declared
}

## The hosted functions and provided entries whose derived names take
## index-derived names, because they would collide with another declaration.
renamed_roots_zig : List(HostedFunctionInfo), List(ProvidesEntry), TypeTable, List(Str) -> Try(List(Str), Str)
renamed_roots_zig = |hosted_functions, provides_list, type_table, symbols|
	TypeNamePlan.disambiguated(
		List.concat(runtime_type_names_zig, symbols),
		[],
		|renamed| declared_roots_zig(hosted_functions, provides_list, type_table, renamed),
	)

## Every top-level name the generated file declares for the host type at
## `type_id` when it emits that type as `struct_name`: the type itself and each
## helper type and function named after it.
type_names_declared_as_zig : TypeTable, U64, Str -> List(Str)
type_names_declared_as_zig = |type_table, type_id, struct_name|
	match type_table.get(type_id) {
		RocRecord(rec) =>
			if rec.name != "" and !type_table.is_zero_sized(type_id) {
				[struct_name, "${struct_name}Release"]
			} else {
				[]
			}
		RocTagUnion(tu) =>
			match type_table.single_variant_payload(type_id, tu) {
				SinglePayloadStruct(_) => [struct_name, "${struct_name}Release"]
				NotSingleVariant => type_names_declared_as_union_zig(type_table, type_id, tu, struct_name)
				SinglePayload(_) => []
				SingleNoPayload => []
			}
		_ => []
	}

## `type_names_declared_as_zig` of the tag union `tu` with several variants.
type_names_declared_as_union_zig : TypeTable, U64, TagUnionRepr, Str -> List(Str)
type_names_declared_as_union_zig = |type_table, type_id, tu, struct_name|
	if tu.name != "" {
		abi_layout = type_table.layout(type_id)
		if abi_layout.tag_union_has_payload() {
			abi_tags = abi_tag_layouts(abi_layout)
			var $names = [
				struct_name,
				"${struct_name}Tag",
				"${struct_name}Payload",
				"${struct_name}Release",
				"decref${struct_name}",
				"incref${struct_name}",
			]
			var $tag_idx = 0
			for tag in tu.tags {
				if abi_tag_has_payload(abi_tag_at(abi_tags, $tag_idx)) and List.len(tag.payload) > 1 {
					$names = $names.append("${struct_name}${capitalize_first(tag.name)}Payload")
				}
				$tag_idx = $tag_idx + 1
			}
			$names
		} else {
			[struct_name]
		}
	} else {
		[]
	}

## What the generated file declares for each named host type when the Roc
## names in `duplicate_names` are emitted under shape-derived names.
declared_types_zig : TypeTable, List(Str) -> List(TypeNamePlan.Declared)
declared_types_zig = |type_table, duplicate_names| {
	var $declared = []
	var $type_id = 0

	for type_info in type_table_entries(type_table) {
		if type_info.shape_id == $type_id {
			match type_info.repr {
				RocRecord(rec) =>
					if rec.name != "" and !type_table.is_zero_sized($type_id) {
						struct_name = record_struct_name(type_table, duplicate_names, $type_id, rec)
						$declared = $declared.append({
							roc_name: rec.name,
							id: $type_id,
							names: type_names_declared_as_zig(type_table, $type_id, struct_name),
						})
					}
				RocTagUnion(tu) =>
					if type_table.declares_tag_union($type_id, tu) {
						struct_name = default_tag_union_struct_name(type_table, duplicate_names, $type_id, tu)
						$declared = $declared.append({
							roc_name: tu.name,
							id: $type_id,
							names: type_names_declared_as_zig(type_table, $type_id, struct_name),
						})
					}
				_ => {}
			}
		}

		$type_id = $type_id + 1
	}

	$declared
}

## Every name the generated file declares before any preferred name or alias
## is chosen, which neither of those may take.
declared_type_names_zig : List(HostedFunctionInfo), List(ProvidesEntry), TypeTable, List(Str) -> List(Str)
declared_type_names_zig = |hosted_functions, provides_list, type_table, duplicate_names| {
	var $names = List.concat(
		reserved_type_names_zig(hosted_functions, type_table, duplicate_names),
		TypeNamePlan.platform_symbols(hosted_functions, provides_list),
	)

	for declared in declared_types_zig(type_table, duplicate_names) {
		$names = List.concat($names, declared.names)
	}

	$names
}

## A named type lends its name to the aliases of the root it is reached
## from, unless that name is ambiguous: a name several host types are emitted
## under denotes none of them, so the root keeps its own name.
type_name_root_alias_base_zig : TypeTable, List(Str), Str, U64 -> Str
type_name_root_alias_base_zig = |type_table, ambiguous_names, fallback, type_id|
	match type_table.get(type_id) {
		RocRecord(rec) =>
			if rec.name != "" and !rec.anonymous and !List.contains(ambiguous_names, rec.name) {
				name_to_struct_name(rec.name)
			} else {
				fallback
			}
		RocTagUnion(tu) =>
			if tu.name != "" and tu.name != "Try" and tu.name != "IOErr" and !List.contains(ambiguous_names, tu.name) {
				name_to_struct_name(tu.name)
			} else {
				fallback
			}
		_ => fallback
	}

## The fields a record's aliases are named from: those of the row its
## declaration is emitted from, which is the first row with its shape.
record_alias_fields_zig : TypeTable, U64 -> List(RecordField)
record_alias_fields_zig = |type_table, type_id|
	match type_table.get(type_table.shape_id(type_id)) {
		RocRecord(declared) => declared.fields
		_ => {
			crash "glue invariant violated: a record's shape id named a row that is not a record"
		}
	}

type_name_roots_zig : List(HostedFunctionInfo), List(ProvidesEntry), TypeTable, List(Str) -> List(TypeNamePlan.Root)
type_name_roots_zig = |hosted_functions, provides_list, type_table, ambiguous_names| {
	var $roots = []

	for func in hosted_functions {
		base = hosted_struct_name_zig(ambiguous_names, func)
		module_base = hosted_module_name_to_struct_name(func.name)

		var $arg_idx = 0
		for arg_type_id in func.arg_type_ids {
			arg_fallback = "${base}Arg${U64.to_str($arg_idx)}"
			$roots = $roots.append({
				alias_base: type_name_root_alias_base_zig(type_table, ambiguous_names, arg_fallback, arg_type_id),
				module_base,
				type_id: arg_type_id,
			})
			$arg_idx = $arg_idx + 1
		}

		$roots = $roots.append({
			alias_base: base,
			module_base,
			type_id: func.ret_type_id,
		})
	}

	var $position = 0
	for entry in provides_list {
		base = provided_struct_name_zig(ambiguous_names, entry, $position)
		module_base = hosted_module_name_to_struct_name(entry.name)
		$position = $position + 1

		match entry.exported {
			ProvidedProcedure(func) => {
				var $arg_idx = 0
				for arg_type_id in func.args {
					arg_fallback = "${base}Arg${U64.to_str($arg_idx)}"
					$roots = $roots.append({
						alias_base: type_name_root_alias_base_zig(type_table, ambiguous_names, arg_fallback, arg_type_id),
						module_base,
						type_id: arg_type_id,
					})
					$arg_idx = $arg_idx + 1
				}

				$roots = $roots.append({
					alias_base: base,
					module_base,
					type_id: func.ret,
				})
			}
			ProvidedData(type_id) => {
				$roots = $roots.append({
					alias_base: type_name_root_alias_base_zig(type_table, ambiguous_names, base, type_id),
					module_base,
					type_id,
				})
			}
		}
	}

	$roots
}

append_type_alias_roots_zig : List(TypeNamePlan.Root), TypeTable, List(Str), Str, Str, U64, List(U64) -> List(TypeNamePlan.Root)
append_type_alias_roots_zig = |roots, type_table, ambiguous_names, alias_base, module_base, type_id, visited_type_ids| {
	if List.contains(visited_type_ids, type_id) {
		return roots
	}

	next_visited = visited_type_ids.append(type_id)
	root_alias_base = type_name_root_alias_base_zig(type_table, ambiguous_names, alias_base, type_id)

	var $roots = roots.append({ alias_base: root_alias_base, module_base, type_id })

	match type_table.get(type_id) {
		RocRecord(_) => {
			for field in record_alias_fields_zig(type_table, type_id) {
				field_base = "${root_alias_base}${RocName.from_str(field.name).to_pascal_clean()}"
				$roots = append_type_alias_roots_zig($roots, type_table, ambiguous_names, field_base, module_base, field.type_id, next_visited)
			}
			$roots
		}
		RocList(elem_id) => append_type_alias_roots_zig($roots, type_table, ambiguous_names, root_alias_base, module_base, elem_id, next_visited)
		RocBox(inner_id) => append_type_alias_roots_zig($roots, type_table, ambiguous_names, root_alias_base, module_base, inner_id, next_visited)
		RocTagUnion(tu) => {
			var $next = $roots
			for tag in tu.tags {
				child_base = "${root_alias_base}${RocName.capitalize_first(tag.name)}"
				for payload_id in tag.payload {
					$next = append_type_alias_roots_zig($next, type_table, ambiguous_names, child_base, module_base, payload_id, next_visited)
				}
			}
			$next
		}
		_ => $roots
	}
}

type_alias_roots_zig : List(HostedFunctionInfo), List(ProvidesEntry), TypeTable, List(Str) -> List(TypeNamePlan.Root)
type_alias_roots_zig = |hosted_functions, provides_list, type_table, ambiguous_names| {
	var $roots = []

	for func in hosted_functions {
		base = hosted_struct_name_zig(ambiguous_names, func)
		module_base = hosted_module_name_to_struct_name(func.name)

		var $arg_idx = 0
		for arg_type_id in func.arg_type_ids {
			arg_fallback = "${base}Arg${U64.to_str($arg_idx)}"
			$roots = append_type_alias_roots_zig($roots, type_table, ambiguous_names, arg_fallback, module_base, arg_type_id, [])
			$arg_idx = $arg_idx + 1
		}

		$roots = append_type_alias_roots_zig($roots, type_table, ambiguous_names, base, module_base, func.ret_type_id, [])
	}

	var $position = 0
	for entry in provides_list {
		base = provided_struct_name_zig(ambiguous_names, entry, $position)
		module_base = hosted_module_name_to_struct_name(entry.name)
		$position = $position + 1

		match entry.exported {
			ProvidedProcedure(func) => {
				var $arg_idx = 0
				for arg_type_id in func.args {
					arg_fallback = "${base}Arg${U64.to_str($arg_idx)}"
					$roots = append_type_alias_roots_zig($roots, type_table, ambiguous_names, arg_fallback, module_base, arg_type_id, [])
					$arg_idx = $arg_idx + 1
				}

				$roots = append_type_alias_roots_zig($roots, type_table, ambiguous_names, base, module_base, func.ret, [])
			}
			ProvidedData(type_id) => {
				$roots = append_type_alias_roots_zig($roots, type_table, ambiguous_names, base, module_base, type_id, [])
			}
		}
	}

	$roots
}

preferred_type_names_zig : List(HostedFunctionInfo), List(ProvidesEntry), TypeTable, List(Str) -> TypeNamePlan.PreferredNames
preferred_type_names_zig = |hosted_functions, provides_list, type_table, duplicate_names|
	TypeNamePlan.from_table(type_table).preferred_names(
		declared_type_names_zig(hosted_functions, provides_list, type_table, duplicate_names),
		type_name_roots_zig(hosted_functions, provides_list, type_table, duplicate_names),
		|type_id, struct_name| type_names_declared_as_zig(type_table, type_id, struct_name),
	)

## Map a type table entry to its Zig type string using structured TypeRepr
type_id_to_zig : TypeTable, List(Str), TypeNamePlan.PreferredNames, U64 -> Str
type_id_to_zig = |type_table, duplicate_names, preferred_names, type_id| {
	# A zero-sized value has no host representation.
	if type_table.is_zero_sized(type_id) {
		return "void"
	}

	type_repr_to_zig(type_table, duplicate_names, preferred_names, type_id, type_table.get(type_id))
}

## Roc lays out I128 and U128 16-aligned on every target. Zig aligns them to 8
## on 32-bit Arm, so their fields state the alignment. A single-variant union
## renders as its payload (`resolve_tag_union_type`), so it is looked through.
zig_field_align : TypeTable, U64 -> Str
zig_field_align = |type_table, type_id|
	match type_table.get(type_id) {
		RocI128 => " align(16)"
		RocU128 => " align(16)"
		RocTagUnion(tu) =>
			match type_table.single_variant_payload(type_id, tu) {
				SinglePayload(payload_id) => zig_field_align(type_table, payload_id)
				_ => ""
			}
		_ => ""
	}

## Render one `extern struct` field declaration for a record field. Unnamed
## nominal-record padding fields become fixed-size byte arrays (`[size]u8`);
## named fields use their resolved Zig type.
zig_record_field_decl : TypeTable, List(Str), TypeNamePlan.PreferredNames, AbiFieldLayout, AbiWidth -> Str
zig_record_field_decl = |type_table, duplicate_names, preferred_names, field, width| {
	field_name = name_to_zig_quoted_ident(field.name)
	zig_type = if field.is_padding {
		"[${U64.to_str(AbiFieldLayout.size(field, width))}]u8"
	} else {
		"${type_id_to_zig(type_table, duplicate_names, preferred_names, field.type_id)}${zig_field_align(type_table, field.type_id)}"
	}
	"    ${field_name}: ${zig_type},\n"
}

## Fields arrive in committed layout order (valid at both pointer widths);
## only per-width padding byte counts differ between the two renderings.
zig_record_fields_decl : TypeTable, List(Str), TypeNamePlan.PreferredNames, List(AbiFieldLayout), AbiWidth -> Str
zig_record_fields_decl = |type_table, duplicate_names, preferred_names, fields, width| {
	var $field_strs = ""
	for field in fields {
		# A zero-sized field occupies no storage and is not a struct member.
		if !field.is_zero_sized() {
			$field_strs = Str.concat($field_strs, zig_record_field_decl(type_table, duplicate_names, preferred_names, field, width))
		}
	}
	$field_strs
}

zig_record_layout_assertions : Str, AbiLayout -> Str
zig_record_layout_assertions = |type_name, abi_layout| {
	if abi_layout.size64 > 0 or abi_layout.size32 > 0 {
		block =
			\\comptime {
			\\    if (@sizeOf(usize) == 8) {
			\\        if (@sizeOf(${type_name}) != ${U64.to_str(abi_layout.size64)}) @compileError("${type_name} size mismatch");
			\\        if (@alignOf(${type_name}) != ${U64.to_str(abi_layout.alignment64)}) @compileError("${type_name} alignment mismatch");
			\\    }
			\\    if (@sizeOf(usize) == 4) {
			\\        if (@sizeOf(${type_name}) != ${U64.to_str(abi_layout.size32)}) @compileError("${type_name} size mismatch");
			\\        if (@alignOf(${type_name}) != ${U64.to_str(abi_layout.alignment32)}) @compileError("${type_name} alignment mismatch");
			\\    }
			\\}
		"${block}\n\n"
	} else {
		""
	}
}

zig_payload_layout_assertions : Str, AbiTagLayout -> Str
zig_payload_layout_assertions = |type_name, tag_layout| {
	if tag_layout.payload_size64 > 0 or tag_layout.payload_size32 > 0 {
		block =
			\\comptime {
			\\    if (@sizeOf(usize) == 8) {
			\\        if (@sizeOf(${type_name}) != ${U64.to_str(tag_layout.payload_size64)}) @compileError("${type_name} size mismatch");
			\\        if (@alignOf(${type_name}) != ${U64.to_str(tag_layout.payload_alignment64)}) @compileError("${type_name} alignment mismatch");
			\\    }
			\\    if (@sizeOf(usize) == 4) {
			\\        if (@sizeOf(${type_name}) != ${U64.to_str(tag_layout.payload_size32)}) @compileError("${type_name} size mismatch");
			\\        if (@alignOf(${type_name}) != ${U64.to_str(tag_layout.payload_alignment32)}) @compileError("${type_name} alignment mismatch");
			\\    }
			\\}
		"${block}\n\n"
	} else {
		""
	}
}

zig_record_struct_decl : Str, Str, Str, Str, Str, Str, AbiLayout -> Str
zig_record_struct_decl = |doc, struct_name, field_strs64, field_strs32, method_decls64, method_decls32, abi_layout| {
	assertions = zig_record_layout_assertions(struct_name, abi_layout)
	decl =
		\\pub const ${struct_name} = if (@sizeOf(usize) == 4) extern struct {
		\\${field_strs32}${method_decls32}} else extern struct {
		\\${field_strs64}${method_decls64}};
	"${doc}${decl}\n\n${assertions}"
}

zig_payload_struct_decl : Str, Str, TypeTable, List(Str), TypeNamePlan.PreferredNames, List(AbiFieldLayout), AbiTagLayout -> Str
zig_payload_struct_decl = |doc, struct_name, type_table, duplicate_names, preferred_names, fields, tag_layout| {
	field_strs64 = zig_record_fields_decl(type_table, duplicate_names, preferred_names, fields, Pointer64)
	field_strs32 = zig_record_fields_decl(type_table, duplicate_names, preferred_names, fields, Pointer32)
	assertions = zig_payload_layout_assertions(struct_name, tag_layout)
	decl =
		\\pub const ${struct_name} = if (@sizeOf(usize) == 4) extern struct {
		\\${field_strs32}} else extern struct {
		\\${field_strs64}};
	"${doc}${decl}\n\n${assertions}"
}

## Convert a TypeRepr to its Zig type string
type_repr_to_zig : TypeTable, List(Str), TypeNamePlan.PreferredNames, U64, TypeRepr -> Str
type_repr_to_zig = |type_table, duplicate_names, preferred_names, type_id, type_repr| {
	match type_repr {
		RocBool => "bool"
		RocBox(inner_id) =>
			match type_table.get(inner_id) {
				RocUnknown(_) => "RocBox"
				_ => {
					inner_zig = type_id_to_zig(type_table, duplicate_names, preferred_names, inner_id)
					if inner_zig == "*anyopaque" {
						"*anyopaque"
					} else if type_table.is_zero_sized(inner_id) {
						# The box points at nothing the host can read.
						"RocBox"
					} else {
						"*${inner_zig}"
					}
				}
			}
		RocStr => "RocStr"
		RocUnit => "void"
		RocU8 => "u8"
		RocU8x16 => "RocU8x16"
		RocI8x16 => "RocI8x16"
		RocU16x8 => "RocU16x8"
		RocI16x8 => "RocI16x8"
		RocU32x4 => "RocU32x4"
		RocI32x4 => "RocI32x4"
		RocU64x2 => "RocU64x2"
		RocI64x2 => "RocI64x2"
		RocU16 => "u16"
		RocU32 => "u32"
		RocU64 => "u64"
		RocU128 => "u128"
		RocI8 => "i8"
		RocI16 => "i16"
		RocI32 => "i32"
		RocI64 => "i64"
		RocI128 => "i128"
		RocF32 => "f32"
		RocF64 => "f64"
		RocDec => "RocDec"
		RocList(elem_id) =>
			match type_table.get(elem_id) {
				# The item has no layout the host can know, so the list has no
				# item type.
				RocUnknown(_) => "RocOpaqueList"
				_ =>
					if is_roc_released(type_table, elem_id) {
						# The items are readable, but the allocation header
						# depends on whether the opaque values they hold are
						# refcounted, which only Roc knows.
						"RocHeldList(${type_id_to_zig(type_table, duplicate_names, preferred_names, elem_id)})"
					} else if is_type_refcounted(type_table, elem_id) {
						"RocList(${type_id_to_zig(type_table, duplicate_names, preferred_names, elem_id)})"
					} else {
						"RocListWith(${type_id_to_zig(type_table, duplicate_names, preferred_names, elem_id)}, false)"
					}
				}
		RocRecord(rec) =>
			if rec.name == "" {
				"*anyopaque"
			} else {
				record_struct_name(type_table, duplicate_names, type_id, rec)
			}
		RocTagUnion(tu) => resolve_tag_union_type(type_table, duplicate_names, preferred_names, type_id, tu)
		# A function stored inside a value is one erased-callable allocation,
		# exactly like `Box(fn)`.
		RocErasedCallable(_) => "RocErasedCallable"
		RocUnknown(_) => "*anyopaque"
	}
}

## Determine whether a type is refcounted (heap-allocated).
## Refcounted types need 2*ptr_width header space in list allocations.
is_type_refcounted : TypeTable, U64 -> Bool
is_type_refcounted = |type_table, type_id| type_table.is_refcounted(type_id)

## True when a host that owns a value of this type cannot release it, because
## the value holds an opaque Roc value. See `HostRcPlan`.
is_roc_released : TypeTable, U64 -> Bool
is_roc_released = |type_table, type_id| type_table.is_roc_released(type_id)

## Comment emitted where a type's `decref` would be, when the type holds an
## opaque Roc value.
roc_released_note : Str -> Str
roc_released_note = |indent|
	"${indent}// No `decref`: this value holds an opaque Roc value, which only Roc can\n${indent}// release. Release its other parts one at a time and pass the opaque value\n${indent}// to a Roc function that takes ownership of it.\n"

is_repr_refcounted : TypeTable, TypeRepr -> Bool
is_repr_refcounted = |type_table, type_repr| type_table.repr_is_refcounted(type_repr)

type_table_entries : TypeTable -> List(TypeInfo)
type_table_entries = |type_table| type_table.entries()

abi_record_fields : AbiLayout -> List(AbiFieldLayout)
abi_record_fields = |abi_layout| abi_layout.record_fields()

abi_tag_layouts : AbiLayout -> List(AbiTagLayout)
abi_tag_layouts = |abi_layout| abi_layout.tag_layouts()

abi_discriminant_offset : AbiLayout, AbiWidth -> U64
abi_discriminant_offset = |abi_layout, width| abi_layout.discriminant_offset(width)

abi_discriminant_size : AbiLayout -> U64
abi_discriminant_size = |abi_layout| abi_layout.discriminant_size()

## Resolve a tag union to a Zig type. A single-variant union is unwrapped to
## its payload, or names the generated struct of its several payloads.
## Multi-variant unions with a name return a generated struct name.
resolve_tag_union_type : TypeTable, List(Str), TypeNamePlan.PreferredNames, U64, TagUnionRepr -> Str
resolve_tag_union_type = |type_table, duplicate_names, preferred_names, type_id, tu|
	match type_table.single_variant_payload(type_id, tu) {
		SinglePayload(payload_id) => type_id_to_zig(type_table, duplicate_names, preferred_names, payload_id)
		SinglePayloadStruct(_) => tag_union_struct_name(type_table, preferred_names, duplicate_names, type_id, tu)
		SingleNoPayload => "void"
		NotSingleVariant =>
			if tu.name != "" {
				tag_union_struct_name(type_table, preferred_names, duplicate_names, type_id, tu)
			} else {
				"*anyopaque"
			}
		}

## Generate the RocList(T) generic type function (static Zig code)
generate_roc_list_generic : Str
generate_roc_list_generic =
	\\/// A generic Roc list. Elements are reference-counted and heap-allocated.
	\\///
	\\/// When `elements_refcounted` is true (the default), an extra `ptr_width` bytes
	\\/// are reserved in the allocation header for the element count, matching the Roc
	\\/// runtime's `allocateWithRefcount` layout. Set to `false` for lists of
	\\/// non-refcounted primitives (e.g. `U8`, `I32`).
	\\pub fn RocList(comptime T: type) type {
	\\    return RocListWith(T, true);
	\\}
	\\
	\\/// Parameterized list constructor; use `RocList(T)` for refcounted elements.
	\\pub fn RocListWith(comptime T: type, comptime elements_refcounted: bool) type {
	\\    return extern struct {
	\\        elements_ptr: ?[*]T,
	\\        length: usize,
	\\        capacity_or_alloc_ptr: usize,
	\\
	\\        const Self = @This();
	\\        const ptr_width = @sizeOf(usize);
	\\        const required_space: usize = if (elements_refcounted) (2 * ptr_width) else ptr_width;
	\\        const header_bytes = @max(required_space, rocAlignOf(T));
	\\        const alloc_align = @max(ptr_width, rocAlignOf(T));
	\\
	\\        /// Return the list elements as a `[]const T` slice.
	\\        pub fn items(self: Self) []const T {
	\\            if (self.elements_ptr) |ptr| return ptr[0..self.length];
	\\            return &[_]T{};
	\\        }
	\\
	\\        /// Return every initialized element in the backing allocation.
	\\        pub fn allocationItems(self: Self) []const T {
	\\            const alloc_ptr = self.getAllocationPtr() orelse return &[_]T{};
	\\            const count = self.allocationElementCount();
	\\            const ptr: [*]const T = @ptrCast(@alignCast(alloc_ptr));
	\\            return ptr[0..count];
	\\        }
	\\
	\\        /// Return the number of elements in the list.
	\\        pub fn len(self: Self) usize {
	\\            return self.length;
	\\        }
	\\
	\\        /// Return true if the list has zero elements.
	\\        pub fn isEmpty(self: Self) bool {
	\\            return self.length == 0;
	\\        }
	\\
	\\        /// Return true if this list is a seamless slice into another allocation.
	\\        /// Slices share the rc slot with their backing allocation; the alloc ptr is
	\\        /// encoded in `capacity_or_alloc_ptr` with the low bit set.
	\\        pub fn isSeamlessSlice(self: Self) bool {
	\\            return (self.capacity_or_alloc_ptr & 1) != 0;
	\\        }
	\\
	\\        /// Return an empty RocList.
	\\        pub fn empty() Self {
	\\            return .{ .elements_ptr = null, .length = 0, .capacity_or_alloc_ptr = 0 };
	\\        }
	\\
	\\        /// Resolve `self` to the start of its backing allocation (the element block
	\\        /// just after the rc slot). Returns `null` for empty lists. Handles both
	\\        /// whole-backing and seamless-slice forms.
	\\        fn getAllocationPtr(self: Self) ?[*]u8 {
	\\            if (self.isSeamlessSlice()) {
	\\                return @as(?[*]u8, @ptrFromInt(self.capacity_or_alloc_ptr & ~@as(usize, 1)));
	\\            }
	\\            const ptr = self.elements_ptr orelse return null;
	\\            return @ptrCast(ptr);
	\\        }
	\\
	\\        fn allocationElementCount(self: Self) usize {
	\\            if (self.isSeamlessSlice() and elements_refcounted) {
	\\                const alloc_ptr = self.getAllocationPtr() orelse return 0;
	\\                const ptr: [*]const usize = @ptrCast(@alignCast(alloc_ptr));
	\\                return (ptr - 2)[0];
	\\            }
	\\            return self.length;
	\\        }
	\\
	\\        /// Allocate a new list with space for `length` elements. Crashes through
	\\        /// `roc_host` if they exceed the largest list Roc supports.
	\\        pub fn allocate(length: usize, roc_host: *RocHost) Self {
	\\            if (length == 0) return empty();
	\\            const total = checkedAllocationSize(length, @sizeOf(T), header_bytes, roc_host);
	\\            const base: [*]u8 = @ptrCast(roc_host.roc_alloc(roc_host, total, alloc_align));
	\\            const data_ptr = base + header_bytes;
	\\            const rc: *isize = @ptrFromInt(@intFromPtr(data_ptr) - @sizeOf(isize));
	\\            rc.* = 1;
	\\            if (elements_refcounted) {
	\\                const count: *usize = @ptrFromInt(@intFromPtr(data_ptr) - (2 * @sizeOf(usize)));
	\\                count.* = length;
	\\            }
	\\            return .{
	\\                .elements_ptr = @ptrCast(@alignCast(data_ptr)),
	\\                .length = length,
	\\                .capacity_or_alloc_ptr = length << 1,
	\\            };
	\\        }
	\\
	\\        /// Create a RocList from a slice, copying elements into a new allocation.
	\\        pub fn fromSlice(slice: []const T, roc_host: *RocHost) Self {
	\\            if (slice.len == 0) return empty();
	\\            const list = allocate(slice.len, roc_host);
	\\            const dest: [*]u8 = @ptrCast(list.elements_ptr.?);
	\\            const src: [*]const u8 = @ptrCast(slice.ptr);
	\\            @memcpy(dest[0 .. slice.len * @sizeOf(T)], src[0 .. slice.len * @sizeOf(T)]);
	\\            return list;
	\\        }
	\\
	\\        /// Drop this reference to the list allocation, freeing it when this was
	\\        /// the last one.
	\\        ///
	\\        /// Shallow: it never touches the elements. To release an owned list whose
	\\        /// elements are refcounted, call that list's generated `decrefListOf...`
	\\        /// helper instead, which drops the elements when this reference is the
	\\        /// last one and then calls this.
	\\        pub fn decref(self: Self, roc_host: *RocHost) void {
	\\            const alloc_ptr = self.getAllocationPtr() orelse return;
	\\            const data_addr = @intFromPtr(alloc_ptr);
	\\            const rc: *isize = @ptrFromInt(data_addr - @sizeOf(isize));
	\\            if (rc.* == 0) return; // REFCOUNT_STATIC_DATA—bytes are in read-only memory
	\\            const prev = @atomicRmw(isize, rc, .Sub, 1, .monotonic);
	\\            if (prev == 1) {
	\\                const base: *anyopaque = @ptrFromInt(data_addr - header_bytes);
	\\                roc_host.roc_dealloc(roc_host, base, alloc_align);
	\\            }
	\\        }
	\\
	\\        /// Recursively release this list and its elements.
	\\        ///
	\\        /// The reference-count decrement claims the final reference atomically
	\\        /// before reading any elements, so concurrent releases cannot skip or
	\\        /// duplicate element teardown.
	\\        pub fn deinit(self: Self, roc_host: *RocHost) void {
	\\            const ItemRelease = if (elements_refcounted) rocReleasePolicy(T) else RocNoopRelease(T);
	\\            self.deinitWith(ItemRelease, roc_host);
	\\        }
	\\
	\\        /// Recursively release with an explicit compiler-generated item policy.
	\\        pub fn deinitWith(self: Self, comptime ItemRelease: type, roc_host: *RocHost) void {
	\\            const alloc_ptr = self.getAllocationPtr() orelse return;
	\\            const data_addr = @intFromPtr(alloc_ptr);
	\\            const rc: *isize = @ptrFromInt(data_addr - @sizeOf(isize));
	\\            if (rc.* == 0) return; // REFCOUNT_STATIC_DATA—elements are in read-only memory
	\\            const prev = @atomicRmw(isize, rc, .Sub, 1, .acq_rel);
	\\            if (prev == 1) {
	\\                if (elements_refcounted) {
	\\                    for (self.allocationItems()) |item| {
	\\                        ItemRelease.release(item, roc_host);
	\\                    }
	\\                }
	\\                const base: *anyopaque = @ptrFromInt(data_addr - header_bytes);
	\\                roc_host.roc_dealloc(roc_host, base, alloc_align);
	\\            }
	\\        }
	\\
	\\        /// Increment the reference count by `amount`.
	\\        pub fn incref(self: Self, amount: isize) void {
	\\            const alloc_ptr = self.getAllocationPtr() orelse return;
	\\            const rc: *isize = @ptrFromInt(@intFromPtr(alloc_ptr) - @sizeOf(isize));
	\\            if (rc.* == 0) return; // REFCOUNT_STATIC_DATA
	\\            _ = @atomicRmw(isize, rc, .Add, amount, .monotonic);
	\\        }
	\\
	\\        /// Return true if this list has a reference count of exactly one.
	\\        pub fn isUnique(self: Self) bool {
	\\            const alloc_ptr = self.getAllocationPtr() orelse return true;
	\\            const rc: *const isize = @ptrFromInt(@intFromPtr(alloc_ptr) - @sizeOf(isize));
	\\            if (rc.* == 0) return true; // REFCOUNT_STATIC_DATA—treated as unique
	\\            return rc.* == 1;
	\\        }
	\\
	\\        /// Return true if this list's allocation has exactly one counted ref.
	\\        pub fn hasOneRef(self: Self) bool {
	\\            const alloc_ptr = self.getAllocationPtr() orelse return false;
	\\            const rc: *const isize = @ptrFromInt(@intFromPtr(alloc_ptr) - @sizeOf(isize));
	\\            return rc.* == 1;
	\\        }
	\\    };
	\\}
	\\

## Generate the list types for lists a host cannot release (static Zig code)
generate_roc_held_lists : Str
generate_roc_held_lists =
	\\/// A Roc list whose items have a type only the application knows.
	\\///
	\\/// This host knows neither the size of an item nor whether items are
	\\/// refcounted, so it cannot read an item, allocate such a list, or release
	\\/// one. It can move the list, retain it, and pass it back to Roc. To release
	\\/// it, pass it to a Roc function that takes ownership of it.
	\\pub const RocOpaqueList = extern struct {
	\\    elements_ptr: ?*anyopaque,
	\\    length: usize,
	\\    capacity_or_alloc_ptr: usize,
	\\
	\\    /// Return the number of items in the list.
	\\    pub fn len(self: RocOpaqueList) usize {
	\\        return self.length;
	\\    }
	\\
	\\    /// Return true if the list has zero items.
	\\    pub fn isEmpty(self: RocOpaqueList) bool {
	\\        return self.length == 0;
	\\    }
	\\
	\\    /// Increment the reference count by `amount`.
	\\    pub fn incref(self: RocOpaqueList, amount: isize) void {
	\\        retainListAllocation(self.elements_ptr, self.capacity_or_alloc_ptr, amount);
	\\    }
	\\};
	\\
	\\/// A Roc list whose items hold opaque Roc values.
	\\///
	\\/// The items have a known layout, so the host can read them. Whether the
	\\/// opaque values inside them are refcounted is known only to Roc, and the
	\\/// list's allocation header depends on it, so the host cannot allocate such
	\\/// a list or release one. It can move the list, retain it, and pass it back
	\\/// to Roc. To release it, pass it to a Roc function that takes ownership of
	\\/// it.
	\\pub fn RocHeldList(comptime T: type) type {
	\\    return extern struct {
	\\        elements_ptr: ?[*]T,
	\\        length: usize,
	\\        capacity_or_alloc_ptr: usize,
	\\
	\\        const Self = @This();
	\\
	\\        /// Return the list items as a `[]const T` slice.
	\\        pub fn items(self: Self) []const T {
	\\            if (self.elements_ptr) |ptr| return ptr[0..self.length];
	\\            return &[_]T{};
	\\        }
	\\
	\\        /// Return the number of items in the list.
	\\        pub fn len(self: Self) usize {
	\\            return self.length;
	\\        }
	\\
	\\        /// Return true if the list has zero items.
	\\        pub fn isEmpty(self: Self) bool {
	\\            return self.length == 0;
	\\        }
	\\
	\\        /// Increment the reference count by `amount`.
	\\        pub fn incref(self: Self, amount: isize) void {
	\\            retainListAllocation(@ptrCast(self.elements_ptr), self.capacity_or_alloc_ptr, amount);
	\\        }
	\\    };
	\\}
	\\
	\\/// Add `amount` references to a list's allocation. The refcount slot sits
	\\/// directly before the allocation's first item whatever the item type is,
	\\/// and a seamless slice names its allocation in `capacity_or_alloc_ptr`.
	\\fn retainListAllocation(elements_ptr: ?*anyopaque, capacity_or_alloc_ptr: usize, amount: isize) void {
	\\    const alloc_addr = if ((capacity_or_alloc_ptr & 1) != 0)
	\\        capacity_or_alloc_ptr & ~@as(usize, 1)
	\\    else
	\\        @intFromPtr(elements_ptr);
	\\    if (alloc_addr == 0) return;
	\\    const rc: *isize = @ptrFromInt(alloc_addr - @sizeOf(isize));
	\\    if (rc.* == 0) return; // REFCOUNT_STATIC_DATA
	\\    _ = @atomicRmw(isize, rc, .Add, amount, .monotonic);
	\\}
	\\

generate_zig_release_support : Str
generate_zig_release_support =
	\\pub fn RocNoopRelease(comptime T: type) type {
	\\    return struct {
	\\        pub fn release(value: T, roc_host: *RocHost) void {
	\\            _ = value;
	\\            _ = roc_host;
	\\        }
	\\    };
	\\}
	\\
	\\/// A zero-runtime-storage release policy for one Roc string.
	\\pub const RocStrRelease = struct {
	\\    pub fn release(value: RocStr, roc_host: *RocHost) void {
	\\        value.decref(roc_host);
	\\    }
	\\};
	\\
	\\/// Compose a list release policy from its item release policy.
	\\pub fn RocListRelease(comptime ListType: type, comptime ItemRelease: type) type {
	\\    return struct {
	\\        pub fn release(value: ListType, roc_host: *RocHost) void {
	\\            value.deinitWith(ItemRelease, roc_host);
	\\        }
	\\    };
	\\}
	\\
	\\/// Release only a list spine whose elements contain no Roc references.
	\\pub fn RocListSpineRelease(comptime ListType: type) type {
	\\    return struct {
	\\        pub fn release(value: ListType, roc_host: *RocHost) void {
	\\            value.decref(roc_host);
	\\        }
	\\    };
	\\}
	\\
	\\pub const RocErasedCallableRelease = struct {
	\\    pub fn release(value: RocErasedCallable, roc_host: *RocHost) void {
	\\        decrefErasedCallable(value, roc_host);
	\\    }
	\\};
	\\
	\\pub fn RocBoxRelease(comptime ValueType: type, comptime PayloadType: type, comptime PayloadRelease: type) type {
	\\    return struct {
	\\        fn releasePayload(data_ptr: ?*anyopaque, roc_host: *RocHost) callconv(.c) void {
	\\            const payload: *PayloadType = @ptrCast(@alignCast(data_ptr orelse return));
	\\            PayloadRelease.release(payload.*, roc_host);
	\\        }
	\\
	\\        pub fn release(value: ValueType, roc_host: *RocHost) void {
	\\            decrefBoxWith(@ptrCast(value), rocAlignOf(PayloadType), true, &releasePayload, roc_host);
	\\        }
	\\    };
	\\}
	\\
	\\pub fn RocBoxSpineRelease(comptime ValueType: type, comptime PayloadType: type) type {
	\\    return struct {
	\\        pub fn release(value: ValueType, roc_host: *RocHost) void {
	\\            decrefBoxWith(@ptrCast(value), rocAlignOf(PayloadType), false, null, roc_host);
	\\        }
	\\    };
	\\}
	\\

## Generate the RocIo vtable-based I/O abstraction
generate_roc_io : Str
generate_roc_io =
	\\/// Minimal I/O abstraction for Roc platform hosts.
	\\///
	\\/// Provides stderr output and fatal-error handling that can be routed
	\\/// to different backends (POSIX, freestanding/WASM, custom).
	\\///
	\\/// Use `RocIo.default()` for most platforms; inject a custom vtable for
	\\/// environments without POSIX stdio (e.g. WASM freestanding).
	\\pub const RocIo = struct {
	\\    ctx: ?*anyopaque,
	\\    vtable: *const VTable,
	\\
	\\    pub const VTable = struct {
	\\        /// Write to stderr. Best-effort: errors are silently ignored.
	\\        writeStderr: *const fn (?*anyopaque, []const u8) void,
	\\        /// Terminate the process or trap. Must not return.
	\\        onFatal: *const fn (?*anyopaque) noreturn,
	\\    };
	\\
	\\    /// Write `data` to stderr (best-effort).
	\\    pub fn writeStderr(self: RocIo, data: []const u8) void {
	\\        self.vtable.writeStderr(self.ctx, data);
	\\    }
	\\
	\\    /// Terminate the process or trap. Does not return.
	\\    pub fn onFatal(self: RocIo) noreturn {
	\\        self.vtable.onFatal(self.ctx);
	\\    }
	\\
	\\    /// Native (POSIX) implementation: writes to stderr, exits with code 1.
	\\    pub fn native() RocIo {
	\\        return .{ .ctx = null, .vtable = &native_vtable };
	\\    }
	\\
	\\    /// Freestanding implementation: no-op stderr, @trap() on fatal.
	\\    pub fn freestanding() RocIo {
	\\        return .{ .ctx = null, .vtable = &freestanding_vtable };
	\\    }
	\\
	\\    /// Select the appropriate implementation for the current build target.
	\\    pub fn default() RocIo {
	\\        if (comptime builtin.os.tag == .freestanding) {
	\\            return freestanding();
	\\        }
	\\        return native();
	\\    }
	\\
	\\    fn nativeWriteStderr(_: ?*anyopaque, data: []const u8) void {
	\\        std.Io.File.stderr().writeStreamingAll(std.Io.Threaded.global_single_threaded.io(), data) catch {};
	\\    }
	\\
	\\    fn nativeOnFatal(_: ?*anyopaque) noreturn {
	\\        std.process.exit(1);
	\\    }
	\\
	\\    fn freestandingWriteStderr(_: ?*anyopaque, _: []const u8) void {}
	\\
	\\    fn freestandingOnFatal(_: ?*anyopaque) noreturn {
	\\        @trap();
	\\    }
	\\
	\\    const native_vtable: VTable = .{
	\\        .writeStderr = &nativeWriteStderr,
	\\        .onFatal = &nativeOnFatal,
	\\    };
	\\
	\\    const freestanding_vtable: VTable = .{
	\\        .writeStderr = &freestandingWriteStderr,
	\\        .onFatal = &freestandingOnFatal,
	\\    };
	\\};
	\\

## Generate the RocEnv host environment struct
generate_roc_env : Str
generate_roc_env =
	\\/// Host environment passed to the Roc runtime.
	\\///
	\\/// Bundles the allocator and I/O backend used by DefaultAllocators
	\\/// and DefaultHandlers.
	\\pub const RocEnv = struct {
	\\    allocator: std.mem.Allocator,
	\\    roc_io: RocIo,
	\\};
	\\

## Generate extern structs for element types found in the type table.
## Scans for Record types and generates Zig extern structs for them.
generate_element_type_structs : TypeTable, List(Str), TypeNamePlan.PreferredNames -> Str
generate_element_type_structs = |type_table, duplicate_names, preferred_names| {
	var $structs = ""
	var $seen_names = []
	var $type_id = 0

	for type_info in type_table_entries(type_table) {
		match type_info.repr {
			RocRecord(rec) =>
				if rec.name != "" and !type_table.is_zero_sized($type_id) {
					struct_name = record_struct_name(type_table, duplicate_names, $type_id, rec)
					if !(List.contains($seen_names, struct_name)) {
						$seen_names = $seen_names.append(struct_name)

						abi_fields = abi_record_fields(type_info.layout)
						field_strs64 = zig_record_fields_decl(type_table, duplicate_names, preferred_names, abi_fields, Pointer64)
						field_strs32 = zig_record_fields_decl(type_table, duplicate_names, preferred_names, abi_fields, Pointer32)
						method_decls32 = generate_record_refcount_methods(type_table, duplicate_names, preferred_names, abi_fields)
						method_decls64 = generate_record_refcount_methods(type_table, duplicate_names, preferred_names, abi_fields)

						$structs = Str.concat(
							$structs,
							zig_record_struct_decl("/// Element type for ${rec.name}\n", struct_name, field_strs64, field_strs32, method_decls64, method_decls32, type_info.layout),
						)
					}
				}
			RocBox(_) => {}
			RocTagUnion(_) => {}
			RocBool => {}
			RocDec => {}
			RocF32 => {}
			RocF64 => {}
			RocErasedCallable(_) => {}
			RocI128 => {}
			RocI16 => {}
			RocI32 => {}
			RocI64 => {}
			RocI8 => {}
			RocList(_) => {}
			RocStr => {}
			RocU128 => {}
			RocU16 => {}
			RocU32 => {}
			RocU64 => {}
			RocU8 => {}
			RocU8x16 => {}
			RocI8x16 => {}
			RocU16x8 => {}
			RocI16x8 => {}
			RocU32x4 => {}
			RocI32x4 => {}
			RocU64x2 => {}
			RocI64x2 => {}
			RocUnit => {}
			RocUnknown(_) => {}
		}

		$type_id = $type_id + 1
	}

	$structs
}

## Generate extern structs for tag union types found in the type table.
## Multi-variant tag unions get a tag enum, payload extern union, and wrapping extern struct.
## Pure enums (all variants have no payload) get just an enum.
generate_tag_union_structs : TypeTable, List(Str), TypeNamePlan.PreferredNames -> Str
generate_tag_union_structs = |type_table, duplicate_names, preferred_names| {
	var $structs = ""
	var $seen_names = []
	var $type_id = 0

	for type_info in type_table_entries(type_table) {
		match type_info.repr {
			RocTagUnion(tu) =>
				match type_table.single_variant_payload($type_id, tu) {
					SinglePayloadStruct(tag_layout) => {
						struct_name = tag_union_struct_name(type_table, preferred_names, duplicate_names, $type_id, tu)
						if !(List.contains($seen_names, struct_name)) {
							$seen_names = $seen_names.append(struct_name)

							abi_fields = tag_layout.payload_fields
							field_strs64 = zig_record_fields_decl(type_table, duplicate_names, preferred_names, abi_fields, Pointer64)
							field_strs32 = zig_record_fields_decl(type_table, duplicate_names, preferred_names, abi_fields, Pointer32)
							method_decls = generate_record_refcount_methods(type_table, duplicate_names, preferred_names, abi_fields)

							$structs = Str.concat(
								$structs,
								zig_record_struct_decl("/// Payloads of the only variant of ${tu.name}, which stores no discriminant.\n", struct_name, field_strs64, field_strs32, method_decls, method_decls, type_info.layout),
							)
						}
					}
					NotSingleVariant =>
						if tu.name != "" {
							struct_name = tag_union_struct_name(type_table, preferred_names, duplicate_names, $type_id, tu)
							if !(List.contains($seen_names, struct_name)) {
								$seen_names = $seen_names.append(struct_name)
								$structs = Str.concat($structs, generate_single_tag_union(type_table, duplicate_names, preferred_names, $type_id, tu, type_info.layout))
							}
						}
					SinglePayload(_) => {}
					SingleNoPayload => {}
				}
			RocBox(_) => {}
			RocRecord(_) => {}
			RocBool => {}
			RocDec => {}
			RocF32 => {}
			RocF64 => {}
			RocErasedCallable(_) => {}
			RocI128 => {}
			RocI16 => {}
			RocI32 => {}
			RocI64 => {}
			RocI8 => {}
			RocList(_) => {}
			RocStr => {}
			RocU128 => {}
			RocU16 => {}
			RocU32 => {}
			RocU64 => {}
			RocU8 => {}
			RocU8x16 => {}
			RocI8x16 => {}
			RocU16x8 => {}
			RocI16x8 => {}
			RocU32x4 => {}
			RocI32x4 => {}
			RocU64x2 => {}
			RocI64x2 => {}
			RocUnit => {}
			RocUnknown(_) => {}
		}

		$type_id = $type_id + 1
	}

	$structs
}

abi_tag_at : List(AbiTagLayout), U64 -> AbiTagLayout
abi_tag_at = |abi_tags, index| {
	match List.get(abi_tags, index) {
		Ok(tag) => tag
		Err(_) => {
			crash "glue invariant violated: missing ABI tag layout at index ${U64.to_str(index)}"
		}
	}
}

abi_tag_has_payload : AbiTagLayout -> Bool
abi_tag_has_payload = |tag| tag.payload_size32 > 0 or tag.payload_size64 > 0

## Generate Zig code for a single multi-variant tag union.
generate_single_tag_union : TypeTable, List(Str), TypeNamePlan.PreferredNames, U64, TagUnionRepr, AbiLayout -> Str
generate_single_tag_union = |type_table, duplicate_names, preferred_names, type_id, tu, abi_layout| {
	tag_snakes = tag_snakes_zig(tu)
	struct_name = tag_union_struct_name(type_table, preferred_names, duplicate_names, type_id, tu)
	disc_type = disc_type_for_size(abi_discriminant_size(abi_layout))
	abi_tags = abi_tag_layouts(abi_layout)

	# Check if this is a pure enum (all variants have no payload)
	is_pure_enum = !abi_layout.tag_union_has_payload()

	if is_pure_enum {
		# Pure enum: just emit the enum type
		method_decls = "    /// Recursively decrement Roc-owned payloads.\n    pub fn decref(self: @This(), roc_host: *RocHost) void {\n        _ = self;\n        _ = roc_host;\n    }\n\n    /// Increment Roc-owned payloads.\n    pub fn incref(self: @This(), amount: isize) void {\n        _ = self;\n        _ = amount;\n    }\n"
		var $variants = ""
		var $idx = 0
		for _tag in tu.tags {
			variant_ident = name_to_zig_quoted_ident(tag_snakes.at($idx))
			$variants = Str.concat($variants, "    ${variant_ident} = ${U64.to_str($idx)},\n")
			$idx = $idx + 1
		}

		assertions = zig_record_layout_assertions(struct_name, abi_layout)
		"/// Tag union: ${tu.name}\npub const ${struct_name} = enum(${disc_type}) {\n${$variants}${method_decls}};\n\n${assertions}"
	} else {
		# Generate tuple structs for any variant with >1 payload
		var $tuple_structs = ""
		var $tag_idx = 0
		for tag in tu.tags {
			tag_layout = abi_tag_at(abi_tags, $tag_idx)
			if abi_tag_has_payload(tag_layout) and List.len(tag.payload) > 1 {
				tuple_name = "${struct_name}${capitalize_first(tag.name)}Payload"
				tuple_doc = "/// Payload struct for ${tag.name} variant.\n"
				$tuple_structs = Str.concat($tuple_structs, zig_payload_struct_decl(tuple_doc, tuple_name, type_table, duplicate_names, preferred_names, tag_layout.payload_fields, tag_layout))
			}
			$tag_idx = $tag_idx + 1
		}

		# Tag enum
		var $enum_variants = ""
		var $idx = 0
		for enum_tag in tu.tags {
			variant_ident = name_to_zig_quoted_ident(enum_tag.name)
			$enum_variants = Str.concat($enum_variants, "    ${variant_ident} = ${U64.to_str($idx)},\n")
			$idx = $idx + 1
		}

		payload_union_name = "${struct_name}Payload"

		# Payload extern union
		var $union_fields = ""
		# Accessors for a payload declared as the union or as aligned bytes.
		var $union_accessors = ""
		var $bytes_accessors = ""
		var $union_tag_idx = 0
		for union_tag in tu.tags {
			tag_layout = abi_tag_at(abi_tags, $union_tag_idx)
			snake = tag_snakes.at($union_tag_idx)
			field_ident = name_to_zig_quoted_ident(snake)
			if !(abi_tag_has_payload(tag_layout)) {
				# No-payload variant: use [0]u8 (Zig extern unions can't have void)
				$union_fields = Str.concat($union_fields, "        ${field_ident}: [0]u8,\n")
			} else if List.len(union_tag.payload) == 1 {
				payload_id = match List.first(union_tag.payload) {
					Ok(pid) => pid
					Err(_) => {
						crash "glue invariant violated: single-payload tag had no payload"
					}
				}
				zig_type = type_id_to_zig(type_table, duplicate_names, preferred_names, payload_id)
				$union_fields = Str.concat($union_fields, "        ${field_ident}: ${zig_type}${zig_field_align(type_table, payload_id)},\n")
				$union_accessors = Str.concat($union_accessors, "    pub fn payload_${snake}(self: *const @This()) ${zig_type} {\n        return self.payload.${field_ident};\n    }\n")
				$bytes_accessors = Str.concat($bytes_accessors, "    pub fn payload_${snake}(self: *const @This()) ${zig_type} {\n        const ptr: *const ${zig_type} = @ptrCast(@alignCast(&self.payload));\n        return ptr.*;\n    }\n")
			} else {
				tuple_name = "${struct_name}${capitalize_first(union_tag.name)}Payload"
				$union_fields = Str.concat($union_fields, "        ${field_ident}: ${tuple_name},\n")
				$union_accessors = Str.concat($union_accessors, "    pub fn payload_${snake}(self: *const @This()) ${tuple_name} {\n        return self.payload.${field_ident};\n    }\n")
				$bytes_accessors = Str.concat($bytes_accessors, "    pub fn payload_${snake}(self: *const @This()) ${tuple_name} {\n        const ptr: *const ${tuple_name} = @ptrCast(@alignCast(&self.payload));\n        return ptr.*;\n    }\n")
			}
			$union_tag_idx = $union_tag_idx + 1
		}

		# Comptime assertions
		method_decls = generate_tag_union_refcount_method_delegates(struct_name, is_roc_released(type_table, type_id))
		assertions = if abi_layout.size64 > 0 or abi_layout.size32 > 0 {
			block =
				\\comptime {
				\\    if (@sizeOf(usize) == 8) {
				\\        if (@sizeOf(${struct_name}) != ${U64.to_str(abi_layout.size64)}) @compileError("${struct_name} size mismatch");
				\\        if (@alignOf(${struct_name}) != ${U64.to_str(abi_layout.alignment64)}) @compileError("${struct_name} alignment mismatch");
				\\        if (@offsetOf(${struct_name}, "tag") != ${U64.to_str(abi_discriminant_offset(abi_layout, Pointer64))}) @compileError("${struct_name} tag offset mismatch");
				\\    }
				\\    if (@sizeOf(usize) == 4) {
				\\        if (@sizeOf(${struct_name}) != ${U64.to_str(abi_layout.size32)}) @compileError("${struct_name} size mismatch");
				\\        if (@alignOf(${struct_name}) != ${U64.to_str(abi_layout.alignment32)}) @compileError("${struct_name} alignment mismatch");
				\\        if (@offsetOf(${struct_name}, "tag") != ${U64.to_str(abi_discriminant_offset(abi_layout, Pointer32))}) @compileError("${struct_name} tag offset mismatch");
				\\    }
				\\}
			"${block}\n\n"
		} else {
			""
		}

		bytes_payload_field = |width| "    payload: [${U64.to_str(abi_discriminant_offset(abi_layout, width))}]u8 align(${U64.to_str(abi_layout.alignment(width))}),\n"
		struct64 = if abi_layout.payload_union_fits(Pointer64) {
			"    payload: ${payload_union_name},\n    tag: ${struct_name}Tag,\n${$union_accessors}"
		} else {
			"${bytes_payload_field(Pointer64)}    tag: ${struct_name}Tag,\n${$bytes_accessors}"
		}
		decl =
			\\/// Tag discriminant for ${tu.name}.
			\\pub const ${struct_name}Tag = enum(${disc_type}) {
			\\${$enum_variants}};
			\\
			\\/// Payload union for ${tu.name}.
			\\pub const ${payload_union_name} = extern union {
			\\${$union_fields}};
			\\
			\\/// Tag union: ${tu.name}
			\\pub const ${struct_name} = if (@sizeOf(usize) == 4) extern struct {
			\\${bytes_payload_field(Pointer32)}    tag: ${struct_name}Tag,
			\\${$bytes_accessors}${method_decls}} else extern struct {
			\\${struct64}${method_decls}};
		"${$tuple_structs}${decl}\n\n${assertions}"
	}
}

disc_type_for_size : U64 -> Str
disc_type_for_size = |size|
	if size <= 1 {
		"u8"
	} else if size == 2 {
		"u16"
	} else if size == 4 {
		"u32"
	} else {
		"u64"
	}

# =============================================================================
# Generated Refcount Helpers
# =============================================================================

indent_lines : Str, Str -> Str
indent_lines = |text, prefix| {
	if text == "" {
		return ""
	}

	lines = Str.split_on(text, "\n")
	var $result = ""
	for line in lines {
		if line != "" {
			$result = Str.concat($result, "${prefix}${line}\n")
		}
	}

	$result
}

box_payload_decref_name : U64 -> Str
box_payload_decref_name = |inner_id| "decrefBoxPayloadType${U64.to_str(inner_id)}"

release_policy_for_type_id : TypeTable, List(Str), TypeNamePlan.PreferredNames, U64 -> Str
release_policy_for_type_id = |type_table, duplicate_names, preferred_names, type_id| {
	if !is_type_refcounted(type_table, type_id) or is_roc_released(type_table, type_id) {
		return ""
	}

	type_zig = type_id_to_zig(type_table, duplicate_names, preferred_names, type_id)
	match type_table.get(type_id) {
		RocStr => "RocStrRelease"
		RocList(elem_id) =>
			if is_type_refcounted(type_table, elem_id) {
				elem_policy = release_policy_for_type_id(type_table, duplicate_names, preferred_names, elem_id)
				if elem_policy == "" {
					""
				} else {
					"RocListRelease(${type_zig}, ${elem_policy})"
				}
			} else {
				"RocListSpineRelease(${type_zig})"
			}
		RocBox(inner_id) =>
			match type_table.get(inner_id) {
				RocUnknown(_) => ""
				_ => {
					inner_zig = type_id_to_zig(type_table, duplicate_names, preferred_names, inner_id)
					if inner_zig == "*anyopaque" {
						""
					} else if is_type_refcounted(type_table, inner_id) {
						inner_policy = release_policy_for_type_id(type_table, duplicate_names, preferred_names, inner_id)
						if inner_policy == "" {
							""
						} else {
							"RocBoxRelease(${type_zig}, ${inner_zig}, ${inner_policy})"
						}
					} else {
						"RocBoxSpineRelease(${type_zig}, ${inner_zig})"
					}
				}
			}
		RocRecord(rec) =>
			if rec.name == "" {
				""
			} else {
				"${record_struct_name(type_table, duplicate_names, type_id, rec)}Release"
			}
		RocTagUnion(tu) =>
			match type_table.single_variant_payload(type_id, tu) {
				SinglePayload(payload_id) => release_policy_for_type_id(type_table, duplicate_names, preferred_names, payload_id)
				SinglePayloadStruct(_) => "${tag_union_struct_name(type_table, preferred_names, duplicate_names, type_id, tu)}Release"
				SingleNoPayload => ""
				NotSingleVariant =>
					if tu.name == "" {
						""
					} else {
						"${tag_union_struct_name(type_table, preferred_names, duplicate_names, type_id, tu)}Release"
					}
				}
		RocErasedCallable(_) => "RocErasedCallableRelease"
		_ => ""
	}
}

## Identifier fragment naming one type inside a generated helper name. It is
## derived from the type's structure rather than its rendered Zig type, so it is
## always a valid identifier and always the same fragment for the same type.
type_ident_zig : TypeTable, List(Str), TypeNamePlan.PreferredNames, U64 -> Str
type_ident_zig = |type_table, duplicate_names, preferred_names, type_id|
	match type_table.get(type_id) {
		RocStr => "Str"
		RocList(elem_id) => "ListOf${type_ident_zig(type_table, duplicate_names, preferred_names, elem_id)}"
		RocBox(inner_id) =>
			match type_table.get(inner_id) {
				_ => "BoxOf${type_ident_zig(type_table, duplicate_names, preferred_names, inner_id)}"
			}
		RocRecord(rec) =>
			if rec.name == "" {
				"Type${U64.to_str(type_id)}"
			} else {
				record_struct_name(type_table, duplicate_names, type_id, rec)
			}
		RocTagUnion(tu) =>
		# Mirrors `resolve_tag_union_type`, except a single-variant union
		# resolves through its payload's fragment: that function can return
		# a rendered type such as `RocList(RocStr)`, which is not an
		# identifier.
			match type_table.single_variant_payload(type_id, tu) {
				SinglePayload(payload_id) => type_ident_zig(type_table, duplicate_names, preferred_names, payload_id)
				SinglePayloadStruct(_) => tag_union_struct_name(type_table, preferred_names, duplicate_names, type_id, tu)
				SingleNoPayload => "Type${U64.to_str(type_id)}"
				NotSingleVariant =>
					if tu.name != "" {
						tag_union_struct_name(type_table, preferred_names, duplicate_names, type_id, tu)
					} else {
						"Type${U64.to_str(type_id)}"
					}
				}
		RocErasedCallable(_) => "ErasedCallable"
		_ => "Type${U64.to_str(type_id)}"
	}

## Name of the generated helper that releases one owned reference to a list
## whose elements are refcounted.
list_decref_helper_name : TypeTable, List(Str), TypeNamePlan.PreferredNames, U64 -> Str
list_decref_helper_name = |type_table, duplicate_names, preferred_names, elem_id|
	"decrefListOf${type_ident_zig(type_table, duplicate_names, preferred_names, elem_id)}"

decref_stmt_for_type_id : TypeTable, List(Str), TypeNamePlan.PreferredNames, U64, Str -> Str
decref_stmt_for_type_id = |type_table, duplicate_names, preferred_names, type_id, expr| {
	if type_table.is_zero_sized(type_id) {
		return ""
	}

	if is_roc_released(type_table, type_id) {
		# Every emitter leaves out the release of a value that holds an opaque
		# Roc value, so reaching this is a generator bug. It must not compile.
		return "    comptime { @compileError(\"generated glue released type id ${U64.to_str(type_id)}, which only Roc can release\"); }\n"
	}

	type_repr = type_table.get(type_id)
	decref_stmt_for_repr(type_table, duplicate_names, preferred_names, type_id, type_repr, expr)
}

decref_stmt_for_repr : TypeTable, List(Str), TypeNamePlan.PreferredNames, U64, TypeRepr, Str -> Str
decref_stmt_for_repr = |type_table, duplicate_names, preferred_names, type_id, type_repr, expr| {
	match type_repr {
		RocStr => "    ${expr}.decref(roc_host);\n"
		RocList(elem_id) => {
			if is_type_refcounted(type_table, elem_id) {
				elem_policy = release_policy_for_type_id(type_table, duplicate_names, preferred_names, elem_id)
				if elem_policy == "" {
					"    comptime { @compileError(\"missing decref helper for refcounted list element type id ${U64.to_str(elem_id)}\"); }\n"
				} else {
					"    ${list_decref_helper_name(type_table, duplicate_names, preferred_names, elem_id)}(${expr}, roc_host);\n"
				}
			} else {
				"    ${expr}.decref(roc_host);\n"
			}
		}
		RocBox(inner_id) =>
			match type_table.get(inner_id) {
				_ => {
					inner_zig = type_id_to_zig(type_table, duplicate_names, preferred_names, inner_id)
					if inner_zig == "*anyopaque" {
						"    decrefBox(@ptrCast(${expr}), roc_host);\n"
					} else if is_type_refcounted(type_table, inner_id) {
						"    decrefBoxWith(@ptrCast(${expr}), rocAlignOf(${inner_zig}), true, &${box_payload_decref_name(inner_id)}, roc_host);\n"
					} else {
						"    decrefBoxWith(@ptrCast(${expr}), rocAlignOf(${inner_zig}), false, null, roc_host);\n"
					}
				}
			}
		RocRecord(rec) => {
			if rec.name == "" {
				""
			} else {
				"    ${expr}.decref(roc_host);\n"
			}
		}
		RocTagUnion(tu) =>
			match type_table.single_variant_payload(type_id, tu) {
				SinglePayload(payload_id) => decref_stmt_for_type_id(type_table, duplicate_names, preferred_names, payload_id, expr)
				SinglePayloadStruct(_) => "    ${expr}.decref(roc_host);\n"
				SingleNoPayload => ""
				NotSingleVariant => {
					if tu.name != "" {
						"    ${expr}.decref(roc_host);\n"
					} else {
						""
					}
				}
			}
		RocErasedCallable(_) => "    decrefErasedCallable(${expr}, roc_host);\n"
		_ => ""
	}
}

incref_stmt_for_type_id : TypeTable, List(Str), TypeNamePlan.PreferredNames, U64, Str -> Str
incref_stmt_for_type_id = |type_table, duplicate_names, preferred_names, type_id, expr| {
	if type_table.is_zero_sized(type_id) {
		return ""
	}

	type_repr = type_table.get(type_id)
	incref_stmt_for_repr(type_table, duplicate_names, preferred_names, type_id, type_repr, expr)
}

incref_stmt_for_repr : TypeTable, List(Str), TypeNamePlan.PreferredNames, U64, TypeRepr, Str -> Str
incref_stmt_for_repr = |type_table, duplicate_names, preferred_names, type_id, type_repr, expr| {
	match type_repr {
		RocStr => "    ${expr}.incref(amount);\n"
		RocList(_) => "    ${expr}.incref(amount);\n"
		RocBox(inner_id) =>
			match type_table.get(inner_id) {
				_ => "    increfBox(@ptrCast(${expr}), amount);\n"
			}
		RocRecord(rec) => {
			if rec.name == "" {
				""
			} else {
				"    ${expr}.incref(amount);\n"
			}
		}
		RocTagUnion(tu) =>
			match type_table.single_variant_payload(type_id, tu) {
				SinglePayload(payload_id) => incref_stmt_for_type_id(type_table, duplicate_names, preferred_names, payload_id, expr)
				SinglePayloadStruct(_) => "    ${expr}.incref(amount);\n"
				SingleNoPayload => ""
				NotSingleVariant =>
					if tu.name != "" {
						"    ${expr}.incref(amount);\n"
					} else {
						""
					}
				}
		RocErasedCallable(_) => "    increfErasedCallable(${expr}, amount);\n"
		_ => ""
	}
}

generate_record_refcount_methods : TypeTable, List(Str), TypeNamePlan.PreferredNames, List(AbiFieldLayout) -> Str
generate_record_refcount_methods = |type_table, duplicate_names, preferred_names, fields| {
	var $decref_body = ""
	var $incref_body = ""
	roc_released = List.any(fields, |field| !field.is_padding and is_roc_released(type_table, field.type_id))

	for field in fields {
		# Padding fields are raw bytes with no Roc type, so they are never
		# refcounted and contribute no incref/decref statements.
		if !field.is_padding {
			field_expr = "value.${name_to_zig_quoted_ident(field.name)}"
			if !roc_released {
				$decref_body = Str.concat($decref_body, decref_stmt_for_type_id(type_table, duplicate_names, preferred_names, field.type_id, field_expr))
			}
			$incref_body = Str.concat($incref_body, incref_stmt_for_type_id(type_table, duplicate_names, preferred_names, field.type_id, field_expr))
		}
	}

	if $decref_body == "" {
		$decref_body = "        _ = value;\n        _ = roc_host;\n"
	} else {
		$decref_body = indent_lines($decref_body, "    ")
	}
	if $incref_body == "" {
		$incref_body = "        _ = value;\n        _ = amount;\n"
	} else {
		$incref_body = indent_lines($incref_body, "    ")
	}

	decref_method = if roc_released {
		roc_released_note("    ")
	} else {
		"    /// Recursively decrement Roc-owned fields.\n    pub fn decref(self: @This(), roc_host: *RocHost) void {\n        const value = self;\n${$decref_body}    }\n"
	}

	"${decref_method}\n    /// Increment Roc-owned fields.\n    pub fn incref(self: @This(), amount: isize) void {\n        const value = self;\n${$incref_body}    }\n"
}

## For each tag of a union, the lowercase name its enum variant, payload union
## member and payload accessor are named from. Every name
## `to_lower_snake_case` gives is lowercase, so a ranked one is no other tag's
## own.
tag_snakes_zig : TagUnionRepr -> TypeNamePlan.MemberIdents
tag_snakes_zig = |tu|
	TypeNamePlan.member_idents(List.map(tu.tags, |tag| tag.name), to_lower_snake_case, "_Member")

generate_tag_payload_refcount_branch : TypeTable, List(Str), TypeNamePlan.PreferredNames, Str, TagVariant, AbiTagLayout, Str -> Str
generate_tag_payload_refcount_branch = |type_table, duplicate_names, preferred_names, snake, tag, abi_tag, mode| {
	variant_ident = name_to_zig_quoted_ident(tag.name)

	if !abi_tag_has_payload(abi_tag) {
		return "        .${variant_ident} => {},\n"
	}

	if List.len(tag.payload) == 1 {
		body =
			match List.first(tag.payload) {
				Ok(payload_id) =>
					if mode == "decref" {
						decref_stmt_for_type_id(type_table, duplicate_names, preferred_names, payload_id, "value.payload_${snake}()")
					} else {
						incref_stmt_for_type_id(type_table, duplicate_names, preferred_names, payload_id, "value.payload_${snake}()")
					}
				Err(_) => {
					crash "glue invariant violated: single-payload tag had no payload"
				}
			}

		if body == "" {
			"        .${variant_ident} => {},\n"
		} else {
			"        .${variant_ident} => {\n${indent_lines(body, "    ")}        },\n"
		}
	} else {
		var $statements = ""
		var $idx = 0
		for payload_id in tag.payload {
			field_expr = "payload._${U64.to_str($idx)}"
			stmt = if mode == "decref" {
				decref_stmt_for_type_id(type_table, duplicate_names, preferred_names, payload_id, field_expr)
			} else {
				incref_stmt_for_type_id(type_table, duplicate_names, preferred_names, payload_id, field_expr)
			}
			$statements = Str.concat($statements, indent_lines(stmt, "    "))
			$idx = $idx + 1
		}

		if $statements == "" {
			"        .${variant_ident} => {},\n"
		} else {
			"        .${variant_ident} => {\n        const payload = value.payload_${snake}();\n${$statements}        },\n"
		}
	}
}

decref_stmt_uses_roc_host_for_type_id : TypeTable, U64 -> Bool
decref_stmt_uses_roc_host_for_type_id = |type_table, type_id| {
	if type_table.is_zero_sized(type_id) {
		return Bool.False
	}

	type_repr = type_table.get(type_id)
	match type_repr {
		RocStr => Bool.True
		RocList(_) => Bool.True
		RocBox(_) => Bool.True
		RocErasedCallable(_) => Bool.True
		RocRecord(rec) => rec.name != ""
		RocTagUnion(tu) =>
			match type_table.single_variant_payload(type_id, tu) {
				SinglePayload(payload_id) => decref_stmt_uses_roc_host_for_type_id(type_table, payload_id)
				SinglePayloadStruct(_) => Bool.True
				SingleNoPayload => Bool.False
				NotSingleVariant => tu.name != ""
			}
		_ => Bool.False
	}
}

incref_stmt_uses_amount_for_type_id : TypeTable, U64 -> Bool
incref_stmt_uses_amount_for_type_id = |type_table, type_id| {
	if type_table.is_zero_sized(type_id) {
		return Bool.False
	}

	type_repr = type_table.get(type_id)
	match type_repr {
		RocStr => Bool.True
		RocList(_) => Bool.True
		RocBox(_) => Bool.True
		RocErasedCallable(_) => Bool.True
		RocRecord(rec) => rec.name != ""
		RocTagUnion(tu) =>
			match type_table.single_variant_payload(type_id, tu) {
				SinglePayload(payload_id) => incref_stmt_uses_amount_for_type_id(type_table, payload_id)
				SinglePayloadStruct(_) => Bool.True
				SingleNoPayload => Bool.False
				NotSingleVariant => tu.name != ""
			}
		_ => Bool.False
	}
}

tag_payload_refcount_uses_param : TypeTable, TagVariant, Str -> Bool
tag_payload_refcount_uses_param = |type_table, tag, mode| {
	if List.is_empty(tag.payload) {
		return Bool.False
	}

	List.any(
		tag.payload,
		|payload_id| {
			if mode == "decref" {
				decref_stmt_uses_roc_host_for_type_id(type_table, payload_id)
			} else {
				incref_stmt_uses_amount_for_type_id(type_table, payload_id)
			}
		},
	)
}

generate_tag_union_refcount_method_delegates : Str, Bool -> Str
generate_tag_union_refcount_method_delegates = |struct_name, roc_released| {
	decref_method = if roc_released {
		roc_released_note("    ")
	} else {
		"    /// Recursively decrement Roc-owned payloads.\n    pub fn decref(self: @This(), roc_host: *RocHost) void {\n        decref${struct_name}(self, roc_host);\n    }\n"
	}

	"${decref_method}\n    /// Increment Roc-owned payloads.\n    pub fn incref(self: @This(), amount: isize) void {\n        incref${struct_name}(self, amount);\n    }\n"
}

generate_tag_union_refcount_helpers : TypeTable, List(Str), TypeNamePlan.PreferredNames, U64, TagUnionRepr -> Str
generate_tag_union_refcount_helpers = |type_table, duplicate_names, preferred_names, type_id, tu| {
	tag_snakes = tag_snakes_zig(tu)
	struct_name = tag_union_struct_name(type_table, preferred_names, duplicate_names, type_id, tu)
	roc_released = is_roc_released(type_table, type_id)
	var $decref_branches = ""
	var $incref_branches = ""
	var $decref_uses_param = Bool.False
	var $incref_uses_param = Bool.False
	abi_tags = (type_table.layout(type_id)).tag_layouts()
	var $tag_index = 0
	for tag in tu.tags {
		abi_tag = abi_tag_at(abi_tags, $tag_index)
		if !roc_released {
			$decref_branches = Str.concat($decref_branches, generate_tag_payload_refcount_branch(type_table, duplicate_names, preferred_names, tag_snakes.at($tag_index), tag, abi_tag, "decref"))
		}
		$incref_branches = Str.concat($incref_branches, generate_tag_payload_refcount_branch(type_table, duplicate_names, preferred_names, tag_snakes.at($tag_index), tag, abi_tag, "incref"))
		if abi_tag_has_payload(abi_tag) {
			$decref_uses_param = $decref_uses_param or tag_payload_refcount_uses_param(type_table, tag, "decref")
			$incref_uses_param = $incref_uses_param or tag_payload_refcount_uses_param(type_table, tag, "incref")
		}
		$tag_index = $tag_index + 1
	}

	decref_unused = if $decref_uses_param {
		""
	} else {
		"    _ = roc_host;\n"
	}
	incref_unused = if $incref_uses_param {
		""
	} else {
		"    _ = amount;\n"
	}

	incref_helper = "fn incref${struct_name}(value: ${struct_name}, amount: isize) void {\n${incref_unused}    switch (value.tag) {\n${$incref_branches}    }\n}\n\n"

	if roc_released {
		incref_helper
	} else {
		"fn decref${struct_name}(value: ${struct_name}, roc_host: *RocHost) void {\n${decref_unused}    switch (value.tag) {\n${$decref_branches}    }\n}\n\n${incref_helper}pub const ${struct_name}Release = struct {\n    pub fn release(value: ${struct_name}, roc_host: *RocHost) void {\n        value.decref(roc_host);\n    }\n};\n\n"
	}
}

generate_record_release_policy : Str -> Str
generate_record_release_policy = |struct_name| {
	"pub const ${struct_name}Release = struct {\n    pub fn release(value: ${struct_name}, roc_host: *RocHost) void {\n        value.decref(roc_host);\n    }\n};\n\n"
}

## Generate one release helper per list type whose elements are refcounted.
##
## `RocList.decref` is a shallow primitive: it drops the list's own reference
## and frees the allocation, and knows nothing about the elements. Releasing an
## owned list therefore needs the element teardown these helpers perform, gated
## on the list's own count reaching zero. That gate is the whole point—dropping
## the elements unconditionally double-frees them whenever another owner still
## holds the list.
generate_list_decref_helpers : TypeTable, List(Str), TypeNamePlan.PreferredNames -> Str
generate_list_decref_helpers = |type_table, duplicate_names, preferred_names| {
	var $helpers = ""
	var $seen_names = []

	for type_info in type_table_entries(type_table) {
		match type_info.repr {
			RocList(elem_id) =>
				if is_type_refcounted(type_table, elem_id) {
					helper_name = list_decref_helper_name(type_table, duplicate_names, preferred_names, elem_id)
					if !(List.contains($seen_names, helper_name)) {
						elem_policy = release_policy_for_type_id(type_table, duplicate_names, preferred_names, elem_id)
						if elem_policy != "" {
							$seen_names = $seen_names.append(helper_name)
							elem_zig = type_id_to_zig(type_table, duplicate_names, preferred_names, elem_id)
							doc = "/// Release one owned reference to a `RocList(${elem_zig})`.\n///\n/// The allocation's final reference is claimed atomically before any element\n/// is read, so concurrent owners cannot skip or duplicate element teardown.\n"
							$helpers = Str.concat(
								$helpers,
								"${doc}pub fn ${helper_name}(value: RocList(${elem_zig}), roc_host: *RocHost) void {\n    value.deinitWith(${elem_policy}, roc_host);\n}\n\n",
							)
						}
					}
				}
			_ => {}
		}
	}

	$helpers
}

generate_box_payload_decref_helpers : TypeTable, List(Str), TypeNamePlan.PreferredNames -> Str
generate_box_payload_decref_helpers = |type_table, duplicate_names, preferred_names| {
	var $helpers = ""
	var $seen_inner_ids = []

	for type_info in type_table_entries(type_table) {
		match type_info.repr {
			RocBox(inner_id) => {
				if !(List.contains($seen_inner_ids, inner_id)) {
					$seen_inner_ids = $seen_inner_ids.append(inner_id)
					match type_table.get(inner_id) {
						_ => {
							inner_zig = type_id_to_zig(type_table, duplicate_names, preferred_names, inner_id)
							if inner_zig != "*anyopaque" and is_type_refcounted(type_table, inner_id) and !is_roc_released(type_table, inner_id) {
								stmt = decref_stmt_for_type_id(type_table, duplicate_names, preferred_names, inner_id, "payload.*")
								$helpers = Str.concat(
									$helpers,
									"fn ${box_payload_decref_name(inner_id)}(data_ptr: ?*anyopaque, roc_host: *RocHost) callconv(.c) void {\n    const payload: *${inner_zig} = @ptrCast(@alignCast(data_ptr orelse return));\n${stmt}}\n\n",
								)
							}
						}
					}
				}
			}
			_ => {}
		}
	}

	$helpers
}

generate_refcount_helpers : TypeTable, List(Str), TypeNamePlan.PreferredNames -> Str
generate_refcount_helpers = |type_table, duplicate_names, preferred_names| {
	var $helpers = ""
	var $seen_names = []
	var $type_id = 0

	for type_info in type_table_entries(type_table) {
		match type_info.repr {
			RocRecord(rec) =>
				if rec.name != "" and !type_table.is_zero_sized($type_id) and !is_roc_released(type_table, $type_id) {
					struct_name = record_struct_name(type_table, duplicate_names, $type_id, rec)
					if !(List.contains($seen_names, struct_name)) {
						$seen_names = $seen_names.append(struct_name)
						$helpers = Str.concat($helpers, generate_record_release_policy(struct_name))
					}
				}
			RocTagUnion(tu) =>
				match type_table.single_variant_payload($type_id, tu) {
					SinglePayloadStruct(_) =>
						if !is_roc_released(type_table, $type_id) {
							struct_name = tag_union_struct_name(type_table, preferred_names, duplicate_names, $type_id, tu)
							if !(List.contains($seen_names, struct_name)) {
								$seen_names = $seen_names.append(struct_name)
								$helpers = Str.concat($helpers, generate_record_release_policy(struct_name))
							}
						}
					NotSingleVariant =>
						if tu.name != "" and type_info.layout.tag_union_has_payload() {
							struct_name = tag_union_struct_name(type_table, preferred_names, duplicate_names, $type_id, tu)
							if !(List.contains($seen_names, struct_name)) {
								$seen_names = $seen_names.append(struct_name)
								$helpers = Str.concat($helpers, generate_tag_union_refcount_helpers(type_table, duplicate_names, preferred_names, $type_id, tu))
							}
						}
					SinglePayload(_) => {}
					SingleNoPayload => {}
				}
			_ => {}
		}

		$type_id = $type_id + 1
	}

	list_helpers = generate_list_decref_helpers(type_table, duplicate_names, preferred_names)
	box_helpers = generate_box_payload_decref_helpers(type_table, duplicate_names, preferred_names)
	all_helpers = Str.concat(Str.concat($helpers, list_helpers), box_helpers)
	if all_helpers == "" {
		""
	} else {
		"// Generated Refcount Helpers\n\n${all_helpers}"
	}
}

generate_release_policy_registry : TypeTable, List(Str), TypeNamePlan.PreferredNames -> Str
generate_release_policy_registry = |type_table, duplicate_names, preferred_names| {
	var $branches = "    if (T == RocStr) return RocStrRelease;\n"
	var $seen_types = ["RocStr"]
	var $type_id = 0

	for _type_info in type_table_entries(type_table) {
		if is_type_refcounted(type_table, $type_id) {
			policy = release_policy_for_type_id(type_table, duplicate_names, preferred_names, $type_id)
			if policy != "" {
				type_zig = type_id_to_zig(type_table, duplicate_names, preferred_names, $type_id)
				if !(List.contains($seen_types, type_zig)) {
					$seen_types = $seen_types.append(type_zig)
					$branches = Str.concat($branches, "    if (T == ${type_zig}) return ${policy};\n")
				}
			}
		}
		$type_id = $type_id + 1
	}

	"\nfn rocReleasePolicy(comptime T: type) type {\n${$branches}    @compileError(\"generated glue has no recursive release policy for \" ++ @typeName(T));\n}\n\n"
}

## ZigGlue must keep distinct concrete types for generic Roc types such as
## `Try` because different hosted functions can use different payload layouts.
## These aliases give platform authors stable API names for secondary names that
## share a concrete layout.
add_type_alias_zig : { content : Str, seen : List(Str) }, Str, Str -> { content : Str, seen : List(Str) }
add_type_alias_zig = |state, alias, target| {
	if alias == target or List.contains(state.seen, alias) {
		state
	} else {
		{
			content: Str.concat(state.content, "pub const ${alias} = ${target};\n"),
			seen: state.seen.append(alias),
		}
	}
}

add_tag_union_aliases_zig : { content : Str, seen : List(Str) }, Str, Str, AbiLayout -> { content : Str, seen : List(Str) }
add_tag_union_aliases_zig = |state, alias, target, abi_layout| {
	# The helper aliases are named after the union's alias, so they are its
	# helpers only when that alias names the union.
	if alias != target and List.contains(state.seen, alias) {
		return state
	}

	with_main_alias = add_type_alias_zig(state, alias, target)

	if abi_layout.tag_union_has_payload() {
		with_payload_alias = add_type_alias_zig(with_main_alias, "${alias}Payload", "${target}Payload")
		add_type_alias_zig(with_payload_alias, "${alias}Tag", "${target}Tag")
	} else {
		with_main_alias
	}
}

generate_platform_type_aliases_zig : List(HostedFunctionInfo), List(ProvidesEntry), TypeTable, List(Str), TypeNamePlan.PreferredNames -> Str
generate_platform_type_aliases_zig = |hosted_functions, provides_list, type_table, duplicate_names, preferred_names| {
	var $state = { content: "", seen: preferred_names.declared_names() }
	name_plan = TypeNamePlan.from_table(type_table)

	for plan in name_plan.alias_plan(type_alias_roots_zig(hosted_functions, provides_list, type_table, duplicate_names)) {
		target = type_id_to_zig(type_table, duplicate_names, preferred_names, plan.type_id)
		$state = match plan.kind {
			PlainAlias => add_type_alias_zig($state, plan.alias, target)
			TagUnionAlias =>
				match type_table.get(plan.type_id) {
					RocTagUnion(_) => add_tag_union_aliases_zig($state, plan.alias, target, type_table.layout(plan.type_id))
					_ => add_type_alias_zig($state, plan.alias, target)
				}
			}
	}

	if $state.content == "" {
		""
	} else {
		"// Platform Type Aliases\n\n${$state.content}\n"
	}
}

# =============================================================================
# String Utilities
# =============================================================================

## Replace all occurrences of a substring
str_replace_all : Str, Str, Str -> Str
str_replace_all = |s, from, to| RocName.replace_all(s, from, to)

## Checks `str_replace_all` for this representative case.
expect str_replace_all("a.b.c", ".", "_") == "a_b_c"

## Checks `str_replace_all` for this representative case.
expect str_replace_all("hello!", "!", "") == "hello"

to_uppercase : U8 -> U8
to_uppercase = |ch| ch - 32

to_lowercase : U8 -> U8
to_lowercase = |ch| ch + 32

## Convert a string to lower_snake_case
to_lower_snake_case : Str -> Str
to_lower_snake_case = |s| RocName.lower_snake_ascii(s)

## Checks `to_lower_snake_case` for this representative case.
expect to_lower_snake_case("FooBar") == "foo_bar"

## Checks `to_lower_snake_case` for this representative case.
expect to_lower_snake_case("fooBar") == "foo_bar"

## Checks `to_lower_snake_case` for this representative case.
expect to_lower_snake_case("foo") == "foo"

## Checks `to_lower_snake_case` for this representative case.
expect to_lower_snake_case("FOO") == "foo"

## Checks `to_lower_snake_case` for this representative case.
expect to_lower_snake_case("Stdout_line") == "stdout_line"

## Capitalize the first character of a string
capitalize_first : Str -> Str
capitalize_first = |s| RocName.capitalize_first(s)

## Checks `capitalize_first` for this representative case.
expect capitalize_first("hello") == "Hello"

## Checks `capitalize_first` for this representative case.
expect capitalize_first("Hello") == "Hello"

## Checks `capitalize_first` for this representative case.
expect capitalize_first("") == ""

# =============================================================================
# Name Conversion
# =============================================================================

## Convert function name to PascalCase struct name (e.g., "Stdout.line!" -> "StdoutLine")
name_to_struct_name : Str -> Str
name_to_struct_name = |name| RocName.from_str(name).to_pascal()

## Checks `name_to_struct_name` for this representative case.
expect name_to_struct_name("Stdout.line!") == "StdoutLine"

## Checks `name_to_struct_name` for this representative case.
expect name_to_struct_name("line!") == "Line"

## Checks `name_to_struct_name` for this representative case.
expect name_to_struct_name("Foo.bar.baz!") == "FooBarBaz"

## Convert function name to snake_case (e.g., "Stdout.line!" -> "stdout_line")
name_to_snake : Str -> Str
name_to_snake = |name| RocName.from_str(name).to_lower_snake()

## Checks `name_to_snake` for this representative case.
expect name_to_snake("Stdout.line!") == "stdout_line"

## Checks `name_to_snake` for this representative case.
expect name_to_snake("line!") == "line"

## Checks `name_to_snake` for this representative case.
expect name_to_snake("Foo.barBaz!") == "foo_bar_baz"

## Checks `name_to_snake` for this representative case.
expect name_to_snake("PartDef.Idx.get!") == "part_def_idx_get"

## Convert function name to camelCase for Zig function names (e.g., "Stdout.line!" -> "hostedStdoutLine")
name_to_camel : Str -> Str
name_to_camel = |name| RocName.from_str(name).to_camel()

## Checks `name_to_camel` for this representative case.
expect name_to_camel("Stdout.line!") == "stdoutLine"

## Checks `name_to_camel` for this representative case.
expect name_to_camel("Echo.line!") == "echoLine"

## Checks `name_to_camel` for this representative case.
expect name_to_camel("PartDef.Idx.get!") == "partDefIdxGet"

## Quote a Roc-derived name as a Zig identifier without changing its identity.
## Keep raw names separate when composing prefixed identifiers such as accessors.
name_to_zig_quoted_ident : Str -> Str
name_to_zig_quoted_ident = |name| "@\"${name}\""

## Checks `name_to_zig_quoted_ident` for this representative case.
expect name_to_zig_quoted_ident("init!") == "@\"init!\""

## Checks `name_to_zig_quoted_ident` for this representative case.
expect name_to_zig_quoted_ident("render!") == "@\"render!\""

## Checks `name_to_zig_quoted_ident` for this representative case.
expect name_to_zig_quoted_ident("answer") == "@\"answer\""

## Lowercase the first character of a string
lowercase_first : Str -> Str
lowercase_first = |s| RocName.lowercase_first(s)

## Checks `lowercase_first` for this representative case.
expect lowercase_first("Hello") == "hello"

## Checks `lowercase_first` for this representative case.
expect lowercase_first("hello") == "hello"

## Checks `lowercase_first` for this representative case.
expect lowercase_first("") == ""

# =============================================================================
# Zig Code Generation
# =============================================================================

## Generate the complete Zig source file
generate_zig_file : List(HostedFunctionInfo), TypeTable, List(ProvidesEntry), List(Str) -> Str
generate_zig_file = |hosted_functions, type_table, provides_list, duplicate_names| {
	preferred_names = preferred_type_names_zig(hosted_functions, provides_list, type_table, duplicate_names)

	file_header
		.concat(generate_imports)
		.concat("\n")
		.concat(generate_host_abi_types)
		.concat("\n")
		.concat(generate_roc_box_helpers)
		.concat("\n")
		.concat(generate_roc_str)
		.concat("\n")
		.concat(generate_roc_list_generic)
		.concat("\n")
		.concat(generate_roc_held_lists)
		.concat("\n")
		.concat(generate_zig_release_support)
		.concat("\n")
		.concat(generate_roc_io)
		.concat("\n")
		.concat(generate_roc_env)
		.concat("\n")
		.concat(generate_element_type_structs(type_table, duplicate_names, preferred_names))
		.concat(generate_tag_union_structs(type_table, duplicate_names, preferred_names))
		.concat(generate_all_record_structs(hosted_functions, type_table, duplicate_names, preferred_names))
		.concat(generate_all_args_structs(hosted_functions, type_table, duplicate_names, preferred_names))
		.concat(generate_platform_type_aliases_zig(hosted_functions, provides_list, type_table, duplicate_names, preferred_names))
		.concat(generate_refcount_helpers(type_table, duplicate_names, preferred_names))
		.concat(generate_release_policy_registry(type_table, duplicate_names, preferred_names))
		.concat("\n")
		.concat(generate_runtime_symbol_externs)
		.concat("\n")
		.concat(generate_zig_arm32_prelude(hosted_functions, type_table, provides_list))
		.concat(generate_hosted_symbol_externs(hosted_functions, type_table, duplicate_names, preferred_names))
		.concat("\n")
		.concat(generate_host_helpers)
		.concat("\n")
		.concat(generate_entrypoint_externs(provides_list, type_table, duplicate_names, preferred_names))
}

## File header comment
file_header : Str
file_header =
	"//! Roc Platform ABI\n//!\n//! This file defines Zig declarations for the direct symbol ABI used by a Roc platform.\n//! It is automatically generated by the Roc glue generator.\n//!\n//! Hosted argument ownership:\n//! - Roc transfers ownership of refcounted arguments to the hosted function.\n//! - The hosted function must release owned refcounted arguments when done, using\n//!   the release call named in each hosted symbol's doc comment below.\n//! - Releasing a container releases its elements only when the container's own\n//!   count reaches zero, which is what compiled Roc code does when it drops one\n//!   it owns. Releasing the elements unconditionally double-frees them whenever\n//!   the Roc caller still holds the container.\n//! - If the host stores or returns an argument, it must retain or transfer ownership explicitly.\n//!\n//! Import this file from the platform host and implement the listed hosted symbols\n//! with the exact natural C ABI signatures shown below.\n\n"

## Import section
generate_imports : Str
generate_imports =
	"const std = @import(\"std\");\nconst builtin = @import(\"builtin\");\n"

## Generate self-contained host ABI type definitions
generate_host_abi_types : Str
generate_host_abi_types =
	\\/// Runtime representation of Roc's fixed-point `Dec` value.
	\\///
	\\/// `num` stores the decimal value scaled by 10^18. Roc lays out Dec 16-aligned
	\\/// on every target, and Zig aligns `i128` to 8 on 32-bit Arm.
	\\pub const RocDec = extern struct {
	\\    num: i128 align(16),
	\\};
	\\
	\\comptime {
	\\    if (@sizeOf(RocDec) != 16) @compileError("RocDec size mismatch");
	\\    if (@alignOf(RocDec) != 16) @compileError("RocDec alignment mismatch");
	\\}
	\\
	\\pub const RocU8x16 = @Vector(16, u8);
	\\pub const RocI8x16 = @Vector(16, i8);
	\\pub const RocU16x8 = @Vector(8, u16);
	\\pub const RocI16x8 = @Vector(8, i16);
	\\pub const RocU32x4 = @Vector(4, u32);
	\\pub const RocI32x4 = @Vector(4, i32);
	\\pub const RocU64x2 = @Vector(2, u64);
	\\pub const RocI64x2 = @Vector(2, i64);
	\\// Roc lays out every vector 16-aligned. Zig aligns a vector type to 8 on
	\\// 32-bit Arm and cannot raise it; there the check is that the type is
	\\// 8-aligned, which Roc's 16-aligned memory meets, and `rocAlignOf` gives
	\\// Roc's alignment wherever the glue computes one. Zig rejects vectors in
	\\// extern aggregates, so no field offset depends on a vector's alignment.
	\\comptime {
	\\    for (.{ RocU8x16, RocI8x16, RocU16x8, RocI16x8, RocU32x4, RocI32x4, RocU64x2, RocI64x2 }) |T| {
	\\        if (@sizeOf(T) != 16) @compileError("Roc SIMD size mismatch");
	\\        if (builtin.cpu.arch == .arm) {
	\\            if (@alignOf(T) != 8) @compileError("Roc SIMD alignment mismatch");
	\\        } else {
	\\            if (@alignOf(T) != 16) @compileError("Roc SIMD alignment mismatch");
	\\        }
	\\    }
	\\}
	\\
	\\/// Roc's alignment for a value of type `T`, for allocation headers and
	\\/// deallocation. It differs from `@alignOf(T)` only on 32-bit Arm, where Zig
	\\/// aligns `i128`, `u128` and vectors to 8 and Roc aligns them to 16. Structs
	\\/// this file declares state their 16-aligned fields, so `@alignOf` is right
	\\/// for them.
	\\pub fn rocAlignOf(comptime T: type) comptime_int {
	\\    return switch (@typeInfo(T)) {
	\\        .int => if (@bitSizeOf(T) == 128) 16 else @alignOf(T),
	\\        .vector => 16,
	\\        else => @alignOf(T),
	\\    };
	\\}
	\\
	\\/// Runtime representation of an opaque `Box(T)` value.
	\\pub const RocBox = ?*anyopaque;
	\\
	\\/// Host-internal allocator and diagnostic context used by helper functions in this file.
	\\///
	\\/// Compiled Roc code does not receive this value. The real host ABI is the set of direct
	\\/// linker symbols declared below (`roc_alloc`, hosted symbols, and provided entrypoints).
	\\pub const RocHost = extern struct {
	\\    env: *anyopaque,
	\\    /// Never returns null; see `roc_alloc` below.
	\\    roc_alloc: *const fn (*RocHost, usize, usize) callconv(.c) *anyopaque,
	\\    roc_dealloc: *const fn (*RocHost, *anyopaque, usize) callconv(.c) void,
	\\    /// Never returns null; see `roc_realloc` below.
	\\    roc_realloc: *const fn (*RocHost, *anyopaque, usize, usize) callconv(.c) *anyopaque,
	\\    roc_dbg: *const fn (*RocHost, [*]const u8, usize) callconv(.c) void,
	\\    roc_expect_failed: *const fn (*RocHost, [*]const u8, usize) callconv(.c) void,
	\\    roc_crashed: *const fn (*RocHost, [*]const u8, usize) callconv(.c) void,
	\\};
	\\
	\\/// The most bytes, and the most elements, a Roc allocation made by this file
	\\/// holds. Roc's own runtime has the same limit: a capacity is stored shifted
	\\/// left by one, so a larger one would lose its high bit.
	\\const max_collection_size: usize = std.math.maxInt(isize);
	\\
	\\const allocation_too_large_message = "Attempted to allocate a collection larger than the platform address space";
	\\
	\\/// Returns the size of an allocation of `header_bytes` followed by `count`
	\\/// elements of `element_size` bytes. Crashes through `roc_host` if the elements
	\\/// exceed `max_collection_size`, rather than wrapping to an allocation smaller
	\\/// than its contents. Zero-sized elements are limited by their count.
	\\fn checkedAllocationSize(count: usize, element_size: usize, header_bytes: usize, roc_host: *RocHost) usize {
	\\    if (count > max_collection_size / @max(element_size, 1)) crashAllocationTooLarge(roc_host);
	\\    return std.math.add(usize, header_bytes, count * element_size) catch crashAllocationTooLarge(roc_host);
	\\}
	\\
	\\/// `RocHost.env` belongs to the host and can have any type, so this reports
	\\/// through the `roc_crashed` callback alone. The callback is allowed to return,
	\\/// and the allocation must not go ahead if it does.
	\\fn crashAllocationTooLarge(roc_host: *RocHost) noreturn {
	\\    @branchHint(.cold);
	\\    roc_host.roc_crashed(roc_host, allocation_too_large_message.ptr, allocation_too_large_message.len);
	\\    @trap();
	\\}
	\\
	\\/// Private erased-callable function pointer stored in `RocErasedCallablePayload`.
	\\///
	\\/// The final `reuse` pointer is nullable. Non-null must be the callable data
	\\/// pointer whose inline capture begins at `capture`; it transfers one owned
	\\/// reference to the callee. The caller must not use or decref that ownership
	\\/// unit after the call. The callee consumes it exactly once, whether or not the
	\\/// result can reuse the allocation.
	\\pub const RocErasedCallableFn = *const fn (*RocHost, ?[*]u8, ?[*]const u8, ?[*]u8, ?[*]u8, *?*const anyopaque) callconv(.c) void;
	\\
	\\/// Final-drop callback for inline erased-callable captures.
	\\pub const RocErasedCallableOnDrop = *const fn (?[*]u8, *RocHost) callconv(.c) void;
	\\
	\\/// Payload header for `Box(function)`.
	\\pub const RocErasedCallablePayload = extern struct {
	\\    callable_fn_ptr: RocErasedCallableFn,
	\\    on_drop: ?RocErasedCallableOnDrop,
	\\    on_copy: ?*const fn (?[*]u8, isize) callconv(.c) void = null,
	\\    capture_size: usize = 0,
	\\};
	\\
	\\/// Runtime representation of `Box(function)`.
	\\pub const RocErasedCallable = ?[*]u8;
	\\
	\\pub const roc_erased_callable_capture_alignment: usize = 16;
	\\pub const roc_erased_callable_payload_alignment: usize = 16;
	\\pub const roc_erased_callable_capture_offset: usize = std.mem.alignForward(usize, @sizeOf(RocErasedCallablePayload), roc_erased_callable_capture_alignment);
	\\
	\\pub fn rocErasedCallablePayloadSize(capture_size: usize) usize {
	\\    return std.math.add(usize, roc_erased_callable_capture_offset, capture_size) catch @panic("Roc erased callable payload size overflow");
	\\}
	\\
	\\pub fn rocErasedCallablePayloadPtr(callable: RocErasedCallable) *RocErasedCallablePayload {
	\\    return @ptrCast(@alignCast(callable orelse unreachable));
	\\}
	\\
	\\pub fn rocErasedCallableCapturePtr(callable: RocErasedCallable) ?[*]u8 {
	\\    const data = callable orelse return null;
	\\    return data + roc_erased_callable_capture_offset;
	\\}
	\\
	\\pub fn rocErasedCallableAllocate(
	\\    roc_host: *RocHost,
	\\    callable_fn_ptr: RocErasedCallableFn,
	\\    on_drop: ?RocErasedCallableOnDrop,
	\\    capture_size: usize,
	\\) RocErasedCallable {
	\\    const ptr_width = @sizeOf(usize);
	\\    const alignment = @max(ptr_width, roc_erased_callable_payload_alignment);
	\\    const extra_bytes = @max(ptr_width, roc_erased_callable_payload_alignment);
	\\    const length = checkedAllocationSize(capture_size, 1, extra_bytes + roc_erased_callable_capture_offset, roc_host);
	\\    const base: [*]u8 = @ptrCast(roc_host.roc_alloc(roc_host, length, alignment));
	\\    const data = base + extra_bytes;
	\\    const rc: *isize = @ptrFromInt(@intFromPtr(data) - @sizeOf(isize));
	\\    rc.* = 1;
	\\    const payload: *RocErasedCallablePayload = @ptrCast(@alignCast(data));
	\\    payload.* = .{ .callable_fn_ptr = callable_fn_ptr, .on_drop = on_drop, .capture_size = capture_size };
	\\    return data;
	\\}
	\\

## Generate self-contained RocBox refcount helpers
generate_roc_box_helpers : Str
generate_roc_box_helpers =
	\\/// Payload drop callback for a boxed value.
	\\///
	\\/// The callback receives the boxed payload data pointer and must recursively
	\\/// decref any Roc refcounted values inside the payload. It must not free the
	\\/// box allocation; `decrefBoxWith` and `freeBoxWith` free it after the callback.
	\\pub const RocBoxPayloadDecref = *const fn (?*anyopaque, *RocHost) callconv(.c) void;
	\\
	\\/// Increment the refcount of a boxed payload data pointer.
	\\pub fn increfBox(data_ptr: ?*anyopaque, amount: isize) void {
	\\    const data = boxDataPtr(data_ptr) orelse return;
	\\    const rc = boxRefcountPtr(data);
	\\    if (rc.* == 0) return; // REFCOUNT_STATIC_DATA
	\\    _ = @atomicRmw(isize, rc, .Add, amount, .monotonic);
	\\}
	\\
	\\/// Allocate a Roc box and return a pointer to its payload data.
	\\pub fn allocateBox(
	\\    payload_size: usize,
	\\    payload_alignment: usize,
	\\    payload_contains_refcounted: bool,
	\\    roc_host: *RocHost,
	\\) *anyopaque {
	\\    const ptr_width = @sizeOf(usize);
	\\    const required_space: usize = if (payload_contains_refcounted) (2 * ptr_width) else ptr_width;
	\\    const header_bytes = @max(required_space, payload_alignment);
	\\    const alloc_alignment = @max(ptr_width, payload_alignment);
	\\    const total = checkedAllocationSize(payload_size, 1, header_bytes, roc_host);
	\\    const base: [*]u8 = @ptrCast(roc_host.roc_alloc(roc_host, total, alloc_alignment));
	\\    const data = base + header_bytes;
	\\    const rc: *isize = @ptrFromInt(@intFromPtr(data) - @sizeOf(isize));
	\\    rc.* = 1;
	\\    return @ptrCast(data);
	\\}
	\\
	\\/// Decrement a pointer-aligned boxed payload with no Roc refcounted values.
	\\pub fn decrefBox(data_ptr: ?*anyopaque, roc_host: *RocHost) void {
	\\    decrefBoxWith(data_ptr, @alignOf(usize), false, null, roc_host);
	\\}
	\\
	\\/// Increment a boxed function closure.
	\\pub fn increfErasedCallable(callable: RocErasedCallable, amount: isize) void {
	\\    const data = callable orelse return;
	\\    increfBox(@ptrCast(data), amount);
	\\}
	\\
	\\/// Decrement a boxed function closure and run its capture drop callback on final release.
	\\pub fn decrefErasedCallable(callable: RocErasedCallable, roc_host: *RocHost) void {
	\\    const data = callable orelse return;
	\\    decrefBoxWith(@ptrCast(data), roc_erased_callable_payload_alignment, false, &dropErasedCallablePayload, roc_host);
	\\}
	\\
	\\fn dropErasedCallablePayload(data_ptr: ?*anyopaque, roc_host: *RocHost) callconv(.c) void {
	\\    const data = data_ptr orelse return;
	\\    const callable: RocErasedCallable = @ptrCast(data);
	\\    const payload = rocErasedCallablePayloadPtr(callable);
	\\    if (payload.on_drop) |on_drop| {
	\\        on_drop(rocErasedCallableCapturePtr(callable), roc_host);
	\\    }
	\\}
	\\
	\\/// Decrement a boxed payload and run payload teardown when this is the final ref.
	\\///
	\\/// `payload_contains_refcounted` must match the value passed to `allocateBox`:
	\\/// it determines the box header size, and is independent of whether a
	\\/// `payload_decref` teardown callback is supplied. A host resource handle such
	\\/// as `Box(U64)` holding a raw pointer has `payload_contains_refcounted = false`
	\\/// even when it provides a teardown callback to free the underlying resource.
	\\pub fn decrefBoxWith(
	\\    data_ptr: ?*anyopaque,
	\\    payload_alignment: usize,
	\\    payload_contains_refcounted: bool,
	\\    payload_decref: ?RocBoxPayloadDecref,
	\\    roc_host: *RocHost,
	\\) void {
	\\    const data = boxDataPtr(data_ptr) orelse return;
	\\    const rc = boxRefcountPtr(data);
	\\    if (rc.* == 0) return; // REFCOUNT_STATIC_DATA
	\\
	\\    const prev = @atomicRmw(isize, rc, .Sub, 1, .monotonic);
	\\    if (prev == 1) {
	\\        if (payload_decref) |callback| callback(data_ptr, roc_host);
	\\        freeBoxAllocation(data, payload_alignment, payload_contains_refcounted, roc_host);
	\\    }
	\\}
	\\
	\\/// Free a boxed payload allocation immediately after running payload teardown.
	\\///
	\\/// See `decrefBoxWith` for the meaning of `payload_contains_refcounted`.
	\\pub fn freeBoxWith(
	\\    data_ptr: ?*anyopaque,
	\\    payload_alignment: usize,
	\\    payload_contains_refcounted: bool,
	\\    payload_decref: ?RocBoxPayloadDecref,
	\\    roc_host: *RocHost,
	\\) void {
	\\    const data = boxDataPtr(data_ptr) orelse return;
	\\    if (payload_decref) |callback| callback(data_ptr, roc_host);
	\\    freeBoxAllocation(data, payload_alignment, payload_contains_refcounted, roc_host);
	\\}
	\\
	\\/// Return true when a boxed payload data pointer has exactly one live ref.
	\\pub fn isUniqueBox(data_ptr: ?*anyopaque) bool {
	\\    const data = boxDataPtr(data_ptr) orelse return true;
	\\    const rc = boxRefcountPtr(data);
	\\    return rc.* == 1;
	\\}
	\\
	\\fn boxDataPtr(data_ptr: ?*anyopaque) ?[*]u8 {
	\\    const ptr = data_ptr orelse return null;
	\\    return @ptrCast(ptr);
	\\}
	\\
	\\fn boxRefcountPtr(data: [*]u8) *isize {
	\\    return @ptrFromInt(@intFromPtr(data) - @sizeOf(isize));
	\\}
	\\
	\\fn freeBoxAllocation(
	\\    data: [*]u8,
	\\    payload_alignment: usize,
	\\    payload_contains_refcounted: bool,
	\\    roc_host: *RocHost,
	\\) void {
	\\    const ptr_width = @sizeOf(usize);
	\\    const required_space: usize = if (payload_contains_refcounted) (2 * ptr_width) else ptr_width;
	\\    const header_bytes = @max(required_space, payload_alignment);
	\\    const alloc_alignment = @max(ptr_width, payload_alignment);
	\\    const base: *anyopaque = @ptrFromInt(@intFromPtr(data) - header_bytes);
	\\    roc_host.roc_dealloc(roc_host, base, alloc_alignment);
	\\}
	\\

## Generate self-contained RocStr type definition
generate_roc_str : Str
generate_roc_str =
	\\/// A Roc string value. Small strings (up to 23 bytes) are stored inline;
	\\/// larger strings are heap-allocated with a reference count.
	\\///
	\\/// `bytes` is never tagged. Operations, host code, glue code, and object-file
	\\/// relocations can use it directly as the UTF-8 byte pointer for non-small
	\\/// strings. Seamless-slice tagging lives in `capacity_or_alloc_ptr` instead.
	\\/// Big-string capacity is stored shifted left by one bit, so max capacity is
	\\/// essentially `std.math.maxInt(isize)` bytes: about 2 GiB on 32-bit targets
	\\/// and 8 EiB on 64-bit targets.
	\\pub const RocStr = extern struct {
	\\    bytes: ?[*]u8,
	\\    capacity_or_alloc_ptr: usize,
	\\    length: usize,
	\\
	\\    const Self = @This();
	\\    const small_string_size = @sizeOf(RocStr);
	\\    const small_str_max_length = small_string_size - 1;
	\\    const small_str_bit: usize = @as(usize, @bitCast(@as(isize, std.math.minInt(isize))));
	\\    const seamless_slice_tag: usize = 1;
	\\
	\\    /// Return the string contents as a `[]const u8` slice.
	\\    pub fn asSlice(self: *const Self) []const u8 {
	\\        return self.asU8ptr()[0..self.len()];
	\\    }
	\\
	\\    /// Return the length of the string in bytes.
	\\    pub fn len(self: Self) usize {
	\\        if (self.isSmallStr()) {
	\\            return @as([*]const u8, @ptrCast(&self))[@sizeOf(Self) - 1] ^ 0b1000_0000;
	\\        } else {
	\\            return self.length;
	\\        }
	\\    }
	\\
	\\    /// Return true if the string has zero length.
	\\    pub fn isEmpty(self: Self) bool {
	\\        return self.len() == 0;
	\\    }
	\\
	\\    /// Return true if this string is stored inline (small string optimization).
	\\    pub fn isSmallStr(self: Self) bool {
	\\        return @as(isize, @bitCast(self.length)) < 0;
	\\    }
	\\
	\\    /// Return true if this string is a seamless slice into another allocation.
	\\    pub fn isSeamlessSlice(self: Self) bool {
	\\        return !self.isSmallStr() and (self.capacity_or_alloc_ptr & seamless_slice_tag) != 0;
	\\    }
	\\
	\\    /// Return a pointer to the raw UTF-8 bytes.
	\\    pub fn asU8ptr(self: *const Self) [*]const u8 {
	\\        if (self.isSmallStr()) {
	\\            return @as([*]const u8, @ptrCast(self));
	\\        } else {
	\\            return @as([*]const u8, @ptrCast(self.bytes));
	\\        }
	\\    }
	\\
	\\    /// Return an empty RocStr.
	\\    pub fn empty() Self {
	\\        return .{ .bytes = null, .capacity_or_alloc_ptr = 0, .length = small_str_bit };
	\\    }
	\\
	\\    /// Create a RocStr from a byte slice, using `roc_host` for heap allocation if needed.
	\\    pub fn fromSlice(slice: []const u8, roc_host: *RocHost) Self {
	\\        if (slice.len < small_string_size) {
	\\            var result = Self.empty();
	\\            const ptr: [*]u8 = @ptrCast(&result);
	\\            @memcpy(ptr[0..slice.len], slice);
	\\            ptr[@sizeOf(Self) - 1] = @as(u8, @intCast(slice.len)) | 0b1000_0000;
	\\            return result;
	\\        } else {
	\\            const ptr_width = @sizeOf(usize);
	\\            const extra_bytes = ptr_width;
	\\            const total = checkedAllocationSize(slice.len, 1, extra_bytes, roc_host);
	\\            const base: [*]u8 = @ptrCast(roc_host.roc_alloc(roc_host, total, @alignOf(usize)));
	\\            const data_ptr = base + extra_bytes;
	\\            const rc: *isize = @ptrFromInt(@intFromPtr(data_ptr) - @sizeOf(isize));
	\\            rc.* = 1;
	\\            @memcpy(data_ptr[0..slice.len], slice.ptr[0..slice.len]);
	\\            return .{
	\\                .bytes = data_ptr,
	\\                .capacity_or_alloc_ptr = slice.len << 1,
	\\                .length = slice.len,
	\\            };
	\\        }
	\\    }
	\\
	\\    /// Decrement the reference count; frees the allocation when it reaches zero.
	\\    pub fn decref(self: Self, roc_host: *RocHost) void {
	\\        if (self.isSmallStr()) return;
	\\        const alloc_ptr = self.getAllocationPtr() orelse return;
	\\        const data_addr = @intFromPtr(alloc_ptr);
	\\        const rc: *isize = @ptrFromInt(data_addr - @sizeOf(isize));
	\\        if (rc.* == 0) return; // REFCOUNT_STATIC_DATA—bytes are in read-only memory
	\\        const prev = @atomicRmw(isize, rc, .Sub, 1, .monotonic);
	\\        if (prev == 1) {
	\\            const ptr_width = @sizeOf(usize);
	\\            const base: *anyopaque = @ptrFromInt(data_addr - ptr_width);
	\\            roc_host.roc_dealloc(roc_host, base, @alignOf(usize));
	\\        }
	\\    }
	\\
	\\    /// Increment the reference count by `amount`.
	\\    pub fn incref(self: Self, amount: isize) void {
	\\        if (self.isSmallStr()) return;
	\\        const alloc_ptr = self.getAllocationPtr() orelse return;
	\\        const rc: *isize = @ptrFromInt(@intFromPtr(alloc_ptr) - @sizeOf(isize));
	\\        if (rc.* == 0) return; // REFCOUNT_STATIC_DATA
	\\        _ = @atomicRmw(isize, rc, .Add, amount, .monotonic);
	\\    }
	\\
	\\    /// Return true if this string has a reference count of exactly one.
	\\    pub fn isUnique(self: Self) bool {
	\\        if (self.isSmallStr()) return true;
	\\        const alloc_ptr = self.getAllocationPtr() orelse return true;
	\\        const rc: *const isize = @ptrFromInt(@intFromPtr(alloc_ptr) - @sizeOf(isize));
	\\        if (rc.* == 0) return true; // REFCOUNT_STATIC_DATA—treated as unique
	\\        return rc.* == 1;
	\\    }
	\\
	\\    fn getAllocationPtr(self: Self) ?[*]u8 {
	\\        if (self.isSeamlessSlice()) {
	\\            return @as(?[*]u8, @ptrFromInt(self.capacity_or_alloc_ptr & ~seamless_slice_tag));
	\\        } else {
	\\            return self.bytes;
	\\        }
	\\    }
	\\};
	\\

## Generate extern structs for record return types using compiler-emitted ABI field offsets.
## Only generates RetRecord structs when ret_type_id resolves to a record in the type table.
## Tag union return types (e.g., Try(Record, Str)) are not yet supported and are skipped.
generate_all_record_structs : List(HostedFunctionInfo), TypeTable, List(Str), TypeNamePlan.PreferredNames -> Str
generate_all_record_structs = |hosted_functions, type_table, duplicate_names, preferred_names| {
	var $structs = ""
	arg_shape = ArgShape.from_table(type_table)
	for func in hosted_functions {
		match arg_shape.record_lookup(func.ret_type_id) {
			ArgRecordFound(record) => {
				struct_name = hosted_struct_name_zig(duplicate_names, func)
				fields64 = zig_record_fields_decl(type_table, duplicate_names, preferred_names, record.fields, Pointer64)
				fields32 = zig_record_fields_decl(type_table, duplicate_names, preferred_names, record.fields, Pointer32)

				doc = "/// Return type record for ${func.name}\n/// Fields ordered by compiler-emitted ABI offsets.\n"
				$structs = Str.concat(
					$structs,
					zig_record_struct_decl(doc, "${struct_name}RetRecord", fields64, fields32, "", "", record.layout),
				)
			}
			ArgNotRecord => {}
		}
	}
	$structs
}

## Generate all argument extern structs
generate_all_args_structs : List(HostedFunctionInfo), TypeTable, List(Str), TypeNamePlan.PreferredNames -> Str
generate_all_args_structs = |hosted_functions, type_table, duplicate_names, preferred_names| {
	var $structs = ""
	for func in hosted_functions {
		$structs = Str.concat($structs, generate_args_struct(func, type_table, duplicate_names, preferred_names))
	}
	$structs
}

## Generate a single argument extern struct (empty string if no args).
## Uses type table for single-record args; positional for multi-arg or primitive args.
generate_args_struct : HostedFunctionInfo, TypeTable, List(Str), TypeNamePlan.PreferredNames -> Str
generate_args_struct = |func, type_table, duplicate_names, preferred_names| {
	struct_name = hosted_struct_name_zig(duplicate_names, func)
	arg_shape = ArgShape.from_table(type_table)

	match arg_shape.hosted_args(func) {
		NoMeaningfulArgs => ""
		SingleRecordArg(record) => {
			fields64 = zig_record_fields_decl(type_table, duplicate_names, preferred_names, record.fields, Pointer64)
			fields32 = zig_record_fields_decl(type_table, duplicate_names, preferred_names, record.fields, Pointer32)
			# This struct is the hosted function's parameter type, so the host
			# releases its owned refcounted fields through these methods.
			methods = generate_record_refcount_methods(type_table, duplicate_names, preferred_names, record.fields)

			doc = "/// Arguments for ${func.name}\n/// Roc signature: ${func.type_str}\n/// Refcounted fields are owned by the hosted function.\n"
			zig_record_struct_decl(doc, "${struct_name}Args", fields64, fields32, methods, methods, record.layout)
		}
		PositionalArgs(arg_type_ids) => {
			var $positional_fields = ""
			var $idx = 0
			for arg_type_id in arg_type_ids {
				zig_type = type_id_to_zig(type_table, duplicate_names, preferred_names, arg_type_id)
				$positional_fields = Str.concat(
					$positional_fields,
					"    arg${U64.to_str($idx)}: ${zig_type}${zig_field_align(type_table, arg_type_id)},\n",
				)
				$idx = $idx + 1
			}

			doc = "/// Arguments for ${func.name}\n/// Roc signature: ${func.type_str}\n/// Refcounted fields are owned by the hosted function.\n"

			"${doc}pub const ${struct_name}Args = extern struct {\n${$positional_fields}};\n\n"
		}
	}
}

## Build a natural C ABI parameter list from Roc function argument type IDs.
direct_param_list : TypeTable, List(Str), TypeNamePlan.PreferredNames, List(U64) -> Str
direct_param_list = |type_table, duplicate_names, preferred_names, arg_type_ids| {
	var $params = ""
	var $idx = 0
	arg_shape = ArgShape.from_table(type_table)

	for arg_type_id in arg_shape.abi_visible_type_ids(arg_type_ids) {
		arg_zig = type_id_to_zig(type_table, duplicate_names, preferred_names, arg_type_id)
		sep = if $params == "" {
			""
		} else {
			", "
		}
		$params = "${$params}${sep}arg${U64.to_str($idx)}: ${arg_zig}"
		$idx = $idx + 1
	}

	$params
}

## Build a hosted symbol parameter list, using the generated Args wrapper for
## anonymous single-record arguments so direct-symbol glue stays readable.
direct_hosted_param_list : TypeTable, List(Str), TypeNamePlan.PreferredNames, HostedFunctionInfo -> Str
direct_hosted_param_list = |type_table, duplicate_names, preferred_names, func| {
	arg_shape = ArgShape.from_table(type_table)
	use_args_wrapper = arg_shape.single_arg_is_anonymous_record(func.arg_type_ids)

	var $params = ""
	var $idx = 0

	for arg_type_id in arg_shape.abi_visible_type_ids(func.arg_type_ids) {
		arg_zig = if use_args_wrapper {
			"${hosted_struct_name_zig(duplicate_names, func)}Args"
		} else {
			type_id_to_zig(type_table, duplicate_names, preferred_names, arg_type_id)
		}
		sep = if $params == "" {
			""
		} else {
			", "
		}
		$params = "${$params}${sep}arg${U64.to_str($idx)}: ${arg_zig}"
		$idx = $idx + 1
	}

	$params
}

## Generate direct extern declarations for the fixed runtime symbols every host defines.
generate_runtime_symbol_externs : Str
generate_runtime_symbol_externs =
	\\// Runtime Symbols
	\\//
	\\// The host defines these linker symbols. Compiled Roc code calls them directly.
	\\
	\\/// Returns `length` bytes aligned to `alignment`. Never returns null: Roc writes through
	\\/// the result without checking it, so a host that cannot allocate must stop the Roc
	\\/// program and not return, exactly as `roc_crashed` does.
	\\pub extern fn roc_alloc(length: usize, alignment: usize) callconv(.c) *anyopaque;
	\\pub extern fn roc_dealloc(ptr: *anyopaque, alignment: usize) callconv(.c) void;
	\\/// Never returns null, under the same rule as `roc_alloc`.
	\\pub extern fn roc_realloc(ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque;
	\\pub extern fn roc_dbg(bytes: [*]const u8, len: usize) callconv(.c) void;
	\\pub extern fn roc_expect_failed(bytes: [*]const u8, len: usize) callconv(.c) void;
	\\/// Must never return: end the process, or longjmp out of the Roc code that called
	\\/// it. Roc code traps right after this call, so returning terminates the process.
	\\pub extern fn roc_crashed(bytes: [*]const u8, len: usize) callconv(.c) void;
	\\

## Generate direct extern declarations for hosted symbols.
generate_hosted_symbol_externs : List(HostedFunctionInfo), TypeTable, List(Str), TypeNamePlan.PreferredNames -> Str
generate_hosted_symbol_externs = |hosted_functions, type_table, duplicate_names, preferred_names| {
	if List.is_empty(hosted_functions) {
		return ""
	}

	var $result = "// Hosted Symbols\n//\n// The platform host must export these symbols with the exact direct C ABI signatures.\n// Refcounted arguments are owned by the hosted function.\n\n"

	for func in hosted_functions {
		params = direct_hosted_param_list(type_table, duplicate_names, preferred_names, func)
		ret_zig = type_id_to_zig(type_table, duplicate_names, preferred_names, func.ret_type_id)
		ownership = hosted_ownership_doc_zig(type_table, duplicate_names, preferred_names, func)
		arm32_check = zig_arm32_hosted_check(type_table, func)
		arm32_doc = if arm32_check == "" {
			""
		} else {
			"/// Zig 0.17 cannot implement this function on 32-bit Arm: see the check below.\n"
		}

		$result = Str.concat(
			$result,
			"/// Hosted symbol for ${func.name}\n/// Roc signature: ${func.type_str}\n${ownership}${arm32_doc}pub extern fn ${func.ffi_symbol}(${params}) callconv(.c) ${ret_zig};\n\n${arm32_check}",
		)
	}

	$result
}

## Document how the host must settle ownership of one hosted function's owned
## arguments and result, naming the exact release call for each argument.
##
## A host author reads this at the signature, which is where the ownership rule
## has to be legible: for a container the release is the generated helper, not
## the container's own shallow `decref`.
hosted_ownership_doc_zig : TypeTable, List(Str), TypeNamePlan.PreferredNames, HostedFunctionInfo -> Str
hosted_ownership_doc_zig = |type_table, duplicate_names, preferred_names, func| {
	arg_shape = ArgShape.from_table(type_table)
	use_args_wrapper = arg_shape.single_arg_is_anonymous_record(func.arg_type_ids)

	var $arg_lines = ""
	var $idx = 0

	for arg_type_id in arg_shape.abi_visible_type_ids(func.arg_type_ids) {
		arg_name = "arg${U64.to_str($idx)}"
		stmt = if is_roc_released(type_table, arg_type_id) {
			"${arg_name} holds an opaque Roc value, which only Roc can release: pass it back to Roc."
		} else if use_args_wrapper {
			if is_type_refcounted(type_table, arg_type_id) {
				"${arg_name}.decref(roc_host);"
			} else {
				""
			}
		} else {
			Str.trim(decref_stmt_for_type_id(type_table, duplicate_names, preferred_names, arg_type_id, arg_name))
		}

		if stmt != "" {
			$arg_lines = Str.concat($arg_lines, "///     ${stmt}\n")
		}

		$idx = $idx + 1
	}

	arg_doc = if $arg_lines == "" {
		""
	} else {
		"/// Owned arguments. Release each exactly once before returning, unless it is\n/// moved into storage or into the result:\n${$arg_lines}"
	}

	ret_doc = if is_type_refcounted(type_table, func.ret_type_id) {
		"/// The result is owned by Roc: return exactly one owned reference.\n"
	} else {
		""
	}

	Str.concat(arg_doc, ret_doc)
}

# =============================================================================
# Zig's 32-bit Arm Arguments
# =============================================================================
#
# Zig 0.17 passes some arguments off the C ABI on 32-bit Arm. AAPCS32, which
# Roc follows, starts an argument at the next free core register or stack
# slot, or at the next even register or 8-aligned slot when it is 8-aligned or
# more, and rounds its size up to 4 bytes. Zig differs for:
# - a struct of at most 64 bytes, aligned to at most 4, with a member wider
#   than 4 bytes, unless it is a float aggregate: Zig passes it as 8-aligned
#   and a multiple of 8 bytes long
#   (https://codeberg.org/ziglang/zig/issues/37018);
# - a struct of more than 64 bytes, aligned to 16: Zig starts it at r0 or at a
#   16-aligned stack slot;
# - a bare `i128` or `u128`: Zig places its four words one by one, so with an
#   earlier argument on the stack it still fills r0-r3, where AAPCS32 puts the
#   whole value on the stack.
#
# Whether that moves an argument depends on the whole signature, so the glue
# places every argument both ways and flags a function only when some argument
# lands in a different place.

## How AAPCS32 (VFP variant) passes one argument on 32-bit Arm:
## - `Core`: `words` four-byte words in core registers and the stack, starting
##   at an even register or an 8-aligned slot when `doubleword`. `zig` is how
##   Zig 0.17 passes it.
## - `Vfp`: `count` members of `slots` S registers each, or `size` bytes on
##   the stack once the VFP registers run out. Zig passes it alike.
Arm32Arg : [
	Core({ words : U64, doubleword : Bool, zig : ZigCoreArg }),
	Vfp({ slots : U64, count : U64, size : U64, doubleword : Bool }),
]

## How Zig 0.17 passes a `Core` argument: as AAPCS32 does, as if it were
## 8-aligned and a multiple of 8 bytes long, starting at a multiple of 16
## bytes, or word by word.
ZigCoreArg : [AsAapcs, RoundedTo8, AlignedTo16, WordByWord]

## Where an argument goes: the first core register it fills (all of it in
## registers, or split with the stack), the first S register, or the stack
## offset.
Arm32Place : [InCore(U64), Split(U64), InVfp(U64), OnStack(U64)]

## The registers and stack bytes the arguments so far have used.
Arm32Used : { next_core : U64, vfp : List(Bool), stack : U64 }

## A float or vector member of a value, as AAPCS32 VFP counts them.
Arm32Member : [F32, F64, Vector]

## How Roc passes a value of this type on 32-bit Arm, as `classifyType` in
## src/layout/abi/arm32.zig decides it. `args_wrapper` is true when the
## generated Zig declares the argument as the hosted function's `Args` struct.
arm32_arg : TypeTable, U64, Bool -> Arm32Arg
arm32_arg = |type_table, type_id, args_wrapper| {
	layout = type_table.layout(type_id)
	doubleword = layout.alignment32 >= 8
	core = Core({
		words: (layout.size32 + 3) // 4,
		doubleword,
		zig: zig_arm32_core_arg(type_table, type_id, args_wrapper),
	})

	match arm32_members(type_table, type_id) {
		Ok(members) => {
			count = List.len(members)
			if members == [Vector] {
				Vfp({ slots: 4, count, size: layout.size32, doubleword })
			} else if count >= 1 and count <= 4 and List.all(members, |member| member == F32) {
				Vfp({ slots: 1, count, size: layout.size32, doubleword })
			} else if count >= 1 and count <= 4 and List.all(members, |member| member == F64) {
				Vfp({ slots: 2, count, size: layout.size32, doubleword })
			} else {
				core
			}
		}
		Err(NotVfp) => core
	}
}

## How Zig 0.17 passes a value of this type that goes in core registers.
zig_arm32_core_arg : TypeTable, U64, Bool -> ZigCoreArg
zig_arm32_core_arg = |type_table, type_id, args_wrapper| {
	layout = type_table.layout(type_id)
	if zig_arm32_bare_int128(type_table, type_id) {
		WordByWord
	} else if layout.size32 > 64 {
		if layout.alignment32 >= 16 {
			AlignedTo16
		} else {
			AsAapcs
		}
	} else if layout.alignment32 <= 4 and zig_arm32_wide_member(type_table, type_id, args_wrapper) {
		RoundedTo8
	} else {
		AsAapcs
	}
}

## Whether the generated Zig declares this argument as a plain `i128` or
## `u128`, which it also does for a single-variant union around one.
zig_arm32_bare_int128 : TypeTable, U64 -> Bool
zig_arm32_bare_int128 = |type_table, type_id|
	match type_table.get(type_id) {
		RocI128 => Bool.True
		RocU128 => Bool.True
		RocTagUnion(tu) =>
			match type_table.single_variant_payload(type_id, tu) {
				SinglePayload(payload_id) => zig_arm32_bare_int128(type_table, payload_id)
				_ => Bool.False
			}
		_ => Bool.False
	}

## The float and vector members of a value, looking through records and
## single-variant unions, as `countFloats` and `countVectors` in
## src/layout/abi/arm32.zig count them. `Err(NotVfp)` when it holds any other
## member, or padding that reserves bytes.
arm32_members : TypeTable, U64 -> Try(List(Arm32Member), [NotVfp])
arm32_members = |type_table, type_id|
	match type_table.get(type_id) {
		RocF32 => Ok([F32])
		RocF64 => Ok([F64])
		RocU8x16 => Ok([Vector])
		RocI8x16 => Ok([Vector])
		RocU16x8 => Ok([Vector])
		RocI16x8 => Ok([Vector])
		RocU32x4 => Ok([Vector])
		RocI32x4 => Ok([Vector])
		RocU64x2 => Ok([Vector])
		RocI64x2 => Ok([Vector])
		RocUnit => Ok([])
		RocRecord(_) => arm32_field_members(type_table, type_table.layout(type_id).record_fields())
		RocTagUnion(tu) =>
			match type_table.single_variant_payload(type_id, tu) {
				SinglePayload(payload_id) => arm32_members(type_table, payload_id)
				SinglePayloadStruct(tag_layout) => arm32_field_members(type_table, tag_layout.payload_fields)
				SingleNoPayload => Ok([])
				NotSingleVariant => Err(NotVfp)
			}
		_ => Err(NotVfp)
	}

arm32_field_members : TypeTable, List(AbiFieldLayout) -> Try(List(Arm32Member), [NotVfp])
arm32_field_members = |type_table, fields| {
	var $members = []
	for field in fields {
		if field.size32 > 0 {
			if field.is_padding {
				return Err(NotVfp)
			}
			$members = List.concat($members, arm32_members(type_table, field.type_id)?)
		}
	}
	Ok($members)
}

## Whether the struct the generated Zig declares for this argument has a
## member wider than 4 bytes on 32-bit targets. Follows how
## `type_repr_to_zig`, `generate_args_struct` and `generate_single_tag_union`
## declare it; a value they declare as a scalar, pointer or enum has none.
zig_arm32_wide_member : TypeTable, U64, Bool -> Bool
zig_arm32_wide_member = |type_table, type_id, args_wrapper|
	if args_wrapper {
		match ArgShape.from_table(type_table).record_lookup(type_id) {
			ArgRecordFound(record) => zig_arm32_wide_field(record.fields)
			ArgNotRecord => {
				crash "glue invariant violated: an Args struct's argument is not a record"
			}
		}
	} else {
		match type_table.get(type_id) {
			RocRecord(rec) => rec.name != "" and zig_arm32_wide_field(type_table.layout(type_id).record_fields())
			RocTagUnion(tu) =>
				match type_table.single_variant_payload(type_id, tu) {
					SinglePayload(payload_id) => zig_arm32_wide_member(type_table, payload_id, Bool.False)
					SinglePayloadStruct(tag_layout) => zig_arm32_wide_field(tag_layout.payload_fields)
					SingleNoPayload => Bool.False
					NotSingleVariant => {
						layout = type_table.layout(type_id)
						# On 32-bit targets: `extern struct { payload: [N]u8, tag }`
						# when a variant has a payload, else an enum.
						tu.name != "" and layout.tag_union_has_payload() and (abi_discriminant_offset(layout, Pointer32) > 4 or abi_discriminant_size(layout) > 4)
					}
				}
			# `RocDec` holds one `i128`.
			RocDec => Bool.True
			_ => Bool.False
		}
	}

zig_arm32_wide_field : List(AbiFieldLayout) -> Bool
zig_arm32_wide_field = |fields| List.any(fields, |field| field.size32 > 4)

## Whether Roc returns a value of this type through a pointer in r0 on 32-bit
## Arm: a composite wider than 4 bytes that is not a float aggregate or a
## vector.
arm32_result_indirect : TypeTable, U64 -> Bool
arm32_result_indirect = |type_table, type_id|
	if type_table.is_zero_sized(type_id) {
		Bool.False
	} else {
		match arm32_arg(type_table, type_id, Bool.False) {
			Vfp(_) => Bool.False
			Core(_) => type_table.layout(type_id).size32 > 4 and !arm32_fundamental(type_table, type_id)
		}
	}

## Whether a value is a C integer or pointer on 32-bit Arm, as
## `fundamentalKind` in src/layout/abi/arm32.zig decides it. Floats and
## vectors are left out: they never reach the caller.
arm32_fundamental : TypeTable, U64 -> Bool
arm32_fundamental = |type_table, type_id|
	match type_table.get(type_id) {
		RocBool => Bool.True
		RocU8 => Bool.True
		RocU16 => Bool.True
		RocU32 => Bool.True
		RocU64 => Bool.True
		RocI8 => Bool.True
		RocI16 => Bool.True
		RocI32 => Bool.True
		RocI64 => Bool.True
		RocBox(_) => Bool.True
		RocErasedCallable(_) => Bool.True
		RocUnknown(_) => Bool.True
		RocTagUnion(tu) =>
			match type_table.single_variant_payload(type_id, tu) {
				SinglePayload(payload_id) => arm32_fundamental(type_table, payload_id)
				NotSingleVariant => !type_table.layout(type_id).tag_union_has_payload()
				SinglePayloadStruct(_) => Bool.False
				SingleNoPayload => Bool.False
			}
		_ => Bool.False
	}

## Place one argument after the ones that used `used`: as AAPCS32 does
## (`assignPhysicalArgsArm32` in src/layout/abi/call.zig), or as Zig 0.17
## does when `as_zig` is true.
arm32_place : Arm32Used, Arm32Arg, Bool -> { place : Arm32Place, used : Arm32Used }
arm32_place = |used, arg, as_zig|
	match arg {
		Core({ words, doubleword, zig }) => {
			passed_as = if as_zig {
				zig
			} else {
				AsAapcs
			}
			match passed_as {
				AsAapcs => arm32_place_core(used, words, arm32_core_boundary(doubleword), Bool.False)
				RoundedTo8 => arm32_place_core(used, arm32_round_up(words, 2), 2, Bool.False)
				AlignedTo16 => arm32_place_core(used, words, 4, Bool.False)
				WordByWord => arm32_place_core(used, words, arm32_core_boundary(doubleword), Bool.True)
			}
		}
		Vfp({ slots, count, size, doubleword }) => arm32_place_vfp(used, { slots, count, size, doubleword })
	}

## Place `words` words in core registers and the stack, starting at a multiple
## of `boundary` words. While arguments are on the stack, AAPCS32 does not
## split another between registers and the stack; `word_by_word` splits anyway.
arm32_place_core : Arm32Used, U64, U64, Bool -> { place : Arm32Place, used : Arm32Used }
arm32_place_core = |used, words, boundary, word_by_word| {
	first = arm32_round_up(used.next_core, boundary)
	if first + words <= 4 {
		{ place: InCore(first), used: { next_core: first + words, vfp: used.vfp, stack: used.stack } }
	} else if first < 4 and (used.stack == 0 or word_by_word) {
		on_stack = (words - (4 - first)) * 4
		{ place: Split(first), used: { next_core: 4, vfp: used.vfp, stack: used.stack + on_stack } }
	} else {
		offset = arm32_round_up(used.stack, boundary * 4)
		{ place: OnStack(offset), used: { next_core: 4, vfp: used.vfp, stack: offset + words * 4 } }
	}
}

## Place floats or a vector in the first free VFP registers that hold them all.
arm32_place_vfp : Arm32Used, { slots : U64, count : U64, size : U64, doubleword : Bool } -> { place : Arm32Place, used : Arm32Used }
arm32_place_vfp = |used, { slots, count, size, doubleword }| {
	total = slots * count
	var $vfp = used.vfp
	var $first = 0
	while $first + total <= 16 {
		if List.all(List.sublist($vfp, { start: $first, len: total }), |taken| !taken) {
			var $slot = $first
			while $slot < $first + total {
				$vfp = match List.set($vfp, $slot, Bool.True) {
					Ok(taken) => taken
					Err(OutOfBounds) => {
						crash "glue invariant violated: S register ${U64.to_str($slot)} is past s15"
					}
				}
				$slot = $slot + 1
			}
			return { place: InVfp($first), used: { next_core: used.next_core, vfp: $vfp, stack: used.stack } }
		}
		$first = $first + slots
	}

	# C.2: a value that does not fit closes the VFP registers.
	offset = arm32_round_up(used.stack, arm32_core_boundary(doubleword) * 4)
	{ place: OnStack(offset), used: { next_core: used.next_core, vfp: List.repeat(Bool.True, 16), stack: offset + arm32_round_up(size, 4) } }
}

## The multiple of words an argument starts at. AAPCS32 caps an argument's
## alignment at 8 bytes.
arm32_core_boundary : Bool -> U64
arm32_core_boundary = |doubleword|
	if doubleword {
		2
	} else {
		1
	}

arm32_round_up : U64, U64 -> U64
arm32_round_up = |value, multiple| (value + multiple - 1) // multiple * multiple

## What Zig 0.17 gets wrong in one signature on 32-bit Arm, by argument index:
## the arguments it places differently from AAPCS32, and the arguments it
## passes its own way that cause that.
ZigArm32Misplaced : { misplaced : List(U64), causes : List({ index : U64, zig : ZigCoreArg }) }

## Place the arguments both ways and compare. `result_indirect` is true when
## r0 holds the result pointer.
zig_arm32_misplaced_args : List(Arm32Arg), Bool -> ZigArm32Misplaced
zig_arm32_misplaced_args = |args, result_indirect| {
	at_entry = {
		next_core: if result_indirect {
			1
		} else {
			0
		},
		vfp: List.repeat(Bool.False, 16),
		stack: 0,
	}
	var $roc_used = at_entry
	var $zig_used = at_entry
	var $misplaced = []
	var $causes = []
	# Arguments that so far only leave different registers or stack slots
	# free. They are causes once a later argument lands elsewhere.
	var $possible_causes = []
	var $index = 0

	for arg in args {
		roc = arm32_place($roc_used, arg, Bool.False)
		zig = arm32_place($zig_used, arg, Bool.True)
		if zig.place != roc.place {
			$misplaced = $misplaced.append($index)
			$causes = List.concat($causes, $possible_causes)
			$possible_causes = []
		}

		# What Zig's own way changes, from where Zig already is.
		match arg {
			Core({ words: _, doubleword: _, zig: passed_as }) => {
				as_aapcs = arm32_place($zig_used, arg, Bool.False)
				cause = { index: $index, zig: passed_as }
				if zig.place != as_aapcs.place and zig.place != roc.place {
					$causes = $causes.append(cause)
				} else if zig != as_aapcs {
					$possible_causes = $possible_causes.append(cause)
				}
			}
			Vfp(_) => {}
		}

		$roc_used = roc.used
		$zig_used = zig.used
		$index = $index + 1
	}

	{ misplaced: $misplaced, causes: $causes }
}

## What Zig 0.17 gets wrong in a hosted function on 32-bit Arm.
zig_arm32_hosted_misplaced : TypeTable, HostedFunctionInfo -> ZigArm32Misplaced
zig_arm32_hosted_misplaced = |type_table, func| {
	arg_shape = ArgShape.from_table(type_table)
	args_wrapper = arg_shape.single_arg_is_anonymous_record(func.arg_type_ids)
	args = arg_shape.abi_visible_type_ids(func.arg_type_ids).map(|type_id| arm32_arg(type_table, type_id, args_wrapper))
	zig_arm32_misplaced_args(args, arm32_result_indirect(type_table, func.ret_type_id))
}

## What Zig 0.17 gets wrong in a provided function on 32-bit Arm.
zig_arm32_provided_misplaced : TypeTable, FunctionSignature -> ZigArm32Misplaced
zig_arm32_provided_misplaced = |type_table, func| {
	args = ArgShape.from_table(type_table).abi_visible_type_ids(func.args).map(|type_id| arm32_arg(type_table, type_id, Bool.False))
	zig_arm32_misplaced_args(args, arm32_result_indirect(type_table, func.ret))
}

## `arg0`, `arg0 and arg1`, `arg0, arg1 and arg2`.
arg_names_zig : List(U64) -> Str
arg_names_zig = |indices| {
	names = indices.map(|index| "arg${U64.to_str(index)}")
	count = List.len(names)
	if count <= 1 {
		Str.join_with(names, "")
	} else {
		"${Str.join_with(List.sublist(names, { start: 0, len: count - 1 }), ", ")} and ${Str.join_with(List.sublist(names, { start: count - 1, len: 1 }), "")}"
	}
}

## A Zig string literal for a 32-bit Arm argument compile error. `remedy` is
## given the arguments to pass in a `Box` instead.
zig_arm32_error_message : Str, Str, ZigArm32Misplaced, (Str -> Str) -> Str
zig_arm32_error_message = |headline, effect, { misplaced, causes }, remedy| {
	causes_text = Str.join_with(causes.map(|cause| "${zig_arm32_cause(cause)}\\n"), "")
	boxed = arg_names_zig(causes.map(|cause| cause.index))
	"\"${headline}\\n${effect} ${arg_names_zig(misplaced)} in the wrong registers or stack slots, so the values would be garbage.\\n${causes_text}${remedy(boxed)}\""
}

## Why Zig 0.17 passes one argument its own way.
zig_arm32_cause : { index : U64, zig : ZigCoreArg } -> Str
zig_arm32_cause = |{ index, zig }| {
	name = "arg${U64.to_str(index)}"
	match zig {
		RoundedTo8 => "${name} is a struct aligned to at most 4 bytes with a member wider than 4 bytes. Zig passes such a struct as if it were 8-byte aligned and a multiple of 8 bytes long, which the Arm C ABI does not (https://codeberg.org/ziglang/zig/issues/37018)."
		AlignedTo16 => "${name} is a struct longer than 64 bytes with a 16-byte aligned member (a Dec, I128 or U128). Zig starts such a struct at a multiple of 16 bytes, where the Arm C ABI needs only a multiple of 8."
		WordByWord => "${name} is an I128 or U128. Zig puts part of it in registers after an earlier argument went to the stack, where the Arm C ABI puts all of it on the stack."
		AsAapcs => {
			crash "glue invariant violated: an argument Zig passes as the C ABI does moved another"
		}
	}
}

## The compile-time check for one hosted function, or "" when Zig places all
## of its arguments as AAPCS32 does.
zig_arm32_hosted_check : TypeTable, HostedFunctionInfo -> Str
zig_arm32_hosted_check = |type_table, func| {
	misplaced = zig_arm32_hosted_misplaced(type_table, func)
	if List.is_empty(misplaced.misplaced) {
		""
	} else {
		message = zig_arm32_error_message(
			"${func.ffi_symbol} (${func.name}): Zig 0.17 cannot implement this hosted function on 32-bit Arm.",
			"It would look for",
			misplaced,
			|boxed| "Write this function in C, and add \\\"${func.ffi_symbol}\\\" to `pub const roc_hosted_outside_zig = .{ ... };` in the host's root source file. Or pass ${boxed} in a Box in its Roc signature.",
		)
		"comptime {\n    if (zig_misplaces_arm32_args and !builtin.is_test and !rocHostedOutsideZig(\"${func.ffi_symbol}\")) @compileError(${message});\n}\n\n"
	}
}

## Declarations the 32-bit Arm checks use, or "" when no symbol needs one.
generate_zig_arm32_prelude : List(HostedFunctionInfo), TypeTable, List(ProvidesEntry) -> Str
generate_zig_arm32_prelude = |hosted_functions, type_table, provides_list| {
	hosted_affected = List.any(hosted_functions, |func| !List.is_empty(zig_arm32_hosted_misplaced(type_table, func).misplaced))
	provided_affected = List.any(
		provides_list,
		|entry|
			match entry.exported {
				ProvidedProcedure(func) => !List.is_empty(zig_arm32_provided_misplaced(type_table, func).misplaced)
				ProvidedData(_) => Bool.False
			},
	)
	shared_decls =
		\\// Zig 0.17 passes some arguments off the C ABI on 32-bit Arm. There, a
		\\// symbol below that it would get wrong is a compile error that says why
		\\// and what to do.
		\\
		\\/// True on 32-bit Arm, where Zig 0.17 passes some structs and 128-bit
		\\/// integers in other registers or stack slots than the C ABI.
		\\const zig_misplaces_arm32_args = builtin.cpu.arch.isArm() or builtin.cpu.arch.isThumb();
		\\
	hosted_decls =
		\\
		\\const rocHostRoot = @import("root");
		\\
		\\/// Whether the host's root source file lists the symbol `value` in
		\\/// `roc_hosted_outside_zig`, the hosted functions it implements in
		\\/// another language, such as C.
		\\///
		\\/// In a test build the root is the test runner, so the list cannot be
		\\/// read, and the checks below leave test builds alone. The host's own
		\\/// build still makes them.
		\\fn rocHostedOutsideZig(comptime value: []const u8) bool {
		\\    if (!@hasDecl(rocHostRoot, "roc_hosted_outside_zig")) return false;
		\\    inline for (rocHostRoot.roc_hosted_outside_zig) |item| {
		\\        if (std.mem.eql(u8, item, value)) return true;
		\\    }
		\\    return false;
		\\}
		\\
	if hosted_affected {
		"${shared_decls}${hosted_decls}\n"
	} else if provided_affected {
		"${shared_decls}\n"
	} else {
		""
	}
}

## A struct of three words, as `Str` and `List` are.
arm32_test_flat3 : Arm32Arg
arm32_test_flat3 = Core({ words: 3, doubleword: Bool.False, zig: AsAapcs })

## A struct of three words holding a `Str`: `{ name : Str }`.
arm32_test_nested3 : Arm32Arg
arm32_test_nested3 = Core({ words: 3, doubleword: Bool.False, zig: RoundedTo8 })

arm32_test_u32 : Arm32Arg
arm32_test_u32 = Core({ words: 1, doubleword: Bool.False, zig: AsAapcs })

## A struct of 80 bytes holding a `Dec`.
arm32_test_large : Arm32Arg
arm32_test_large = Core({ words: 20, doubleword: Bool.True, zig: AlignedTo16 })

arm32_test_i128 : Arm32Arg
arm32_test_i128 = Core({ words: 4, doubleword: Bool.True, zig: WordByWord })

arm32_test_f64 : Arm32Arg
arm32_test_f64 = Vfp({ slots: 2, count: 1, size: 8, doubleword: Bool.True })

## The arguments Zig misplaces after a result pointer in r0.
arm32_test_after_result : List(Arm32Arg) -> List(U64)
arm32_test_after_result = |args| zig_arm32_misplaced_args(args, Bool.True).misplaced

## The arguments Zig misplaces when the first one is at r0.
arm32_test_from_r0 : List(Arm32Arg) -> List(U64)
arm32_test_from_r0 = |args| zig_arm32_misplaced_args(args, Bool.False).misplaced

## The fx platform's `Host.get_greeting!`: `{ name : Str }` after the result pointer.
expect arm32_test_after_result([arm32_test_nested3]) == [0]

## The same struct at r0, with nothing after it, lands alike.
expect arm32_test_from_r0([arm32_test_nested3]) == []

## At r0 it takes r0-r3 in Zig, not r0-r2, so a `U32` after it moves to the
## stack. The struct is the cause.
expect zig_arm32_misplaced_args([arm32_test_nested3, arm32_test_u32], Bool.False) == { misplaced: [1], causes: [{ index: 0, zig: RoundedTo8 }] }

## The second struct starts at r3 or on the stack at offset 0 because of the
## first, and nothing follows it, so only the first is a cause.
expect zig_arm32_misplaced_args([arm32_test_nested3, arm32_test_nested3], Bool.False) == { misplaced: [1], causes: [{ index: 0, zig: RoundedTo8 }] }

## A flat three-word struct after the result pointer lands alike.
expect arm32_test_after_result([arm32_test_flat3]) == []

## On the stack at offset 0 it lands alike; at offset 4 Zig skips to 8.
expect arm32_test_from_r0([arm32_test_u32, arm32_test_u32, arm32_test_u32, arm32_test_u32, arm32_test_nested3]) == []
expect arm32_test_from_r0([arm32_test_u32, arm32_test_u32, arm32_test_u32, arm32_test_u32, arm32_test_u32, arm32_test_nested3]) == [5]

## An `F64` takes d0 either way; only the core arguments count.
expect arm32_test_after_result([arm32_test_f64, arm32_test_nested3]) == [1]

## A large 16-aligned struct at r0 lands alike. After the result pointer or a
## `U32` it starts at r2, and Zig moves all of it to the stack.
expect arm32_test_from_r0([arm32_test_large]) == []
expect arm32_test_after_result([arm32_test_large]) == [0]
expect arm32_test_from_r0([arm32_test_u32, arm32_test_large]) == [1]

## On the stack it starts at a multiple of 8, and in Zig of 16.
expect arm32_test_from_r0(List.concat(List.repeat(arm32_test_u32, 4), [arm32_test_large])) == []
expect arm32_test_from_r0(List.concat(List.repeat(arm32_test_u32, 6), [arm32_test_large])) == [6]

## An `I128` is split between r2-r3 and the stack alike while the stack is
## empty. With the ninth `F64` on the stack, only Zig still uses r2-r3.
expect arm32_test_from_r0([arm32_test_u32, arm32_test_i128]) == []
expect arm32_test_from_r0(List.concat(List.repeat(arm32_test_f64, 9), [arm32_test_u32, arm32_test_i128])) == [10]

## All of it fits in r0-r3, so it lands alike.
expect arm32_test_from_r0(List.concat(List.repeat(arm32_test_f64, 9), [arm32_test_i128])) == []

# =============================================================================
# Host Helper Utilities
# =============================================================================

## Generate DefaultAllocators, DefaultHandlers, and makeRocHost helpers.
## These are static Zig code blocks that don't depend on specific hosted functions.
generate_host_helpers : Str
generate_host_helpers =
	generate_default_allocators
		.concat("\n")
		.concat(generate_default_handlers)
		.concat("\n")
		.concat(generate_make_roc_host)

## Generate the DefaultAllocators struct
generate_default_allocators : Str
generate_default_allocators =
	\\/// Default memory management functions for Roc platforms.
	\\///
	\\/// Uses `RocEnv.allocator` for allocation. Each allocation prepends
	\\/// size metadata so that dealloc/realloc can recover the original
	\\/// allocation size (required because `roc_dealloc` receives no length).
	\\pub const DefaultAllocators = struct {
	\\    /// Allocate memory for the Roc runtime.
	\\    pub fn rocAlloc(roc_host: *RocHost, length: usize, alignment: usize) callconv(.c) *anyopaque {
	\\        const env: *RocEnv = @ptrCast(@alignCast(roc_host.env));
	\\        const allocator = env.allocator;
	\\
	\\        const min_alignment: usize = @max(alignment, @alignOf(usize));
	\\        const align_enum = std.mem.Alignment.fromByteUnits(min_alignment);
	\\        const size_storage_bytes = min_alignment;
	\\        // A length whose size prefix overflows `usize` cannot be allocated.
	\\        const total_size = std.math.add(usize, length, size_storage_bytes) catch {
	\\            env.roc_io.writeStderr("roc_alloc: out of memory\\n");
	\\            env.roc_io.onFatal();
	\\        };
	\\
	\\        const base_ptr = allocator.rawAlloc(total_size, align_enum, @returnAddress()) orelse {
	\\            env.roc_io.writeStderr("roc_alloc: out of memory\\n");
	\\            env.roc_io.onFatal();
	\\        };
	\\
	\\        // Store total size immediately before the user data pointer
	\\        const size_ptr: *usize = @ptrFromInt(@intFromPtr(base_ptr) + size_storage_bytes - @sizeOf(usize));
	\\        size_ptr.* = total_size;
	\\
	\\        return @ptrFromInt(@intFromPtr(base_ptr) + size_storage_bytes);
	\\    }
	\\
	\\    /// Free memory previously allocated by `rocAlloc`.
	\\    pub fn rocDealloc(roc_host: *RocHost, ptr: *anyopaque, alignment: usize) callconv(.c) void {
	\\        const env: *RocEnv = @ptrCast(@alignCast(roc_host.env));
	\\        const allocator = env.allocator;
	\\
	\\        const min_alignment: usize = @max(alignment, @alignOf(usize));
	\\        const align_enum = std.mem.Alignment.fromByteUnits(min_alignment);
	\\        const size_storage_bytes = min_alignment;
	\\
	\\        const size_ptr: *const usize = @ptrFromInt(@intFromPtr(ptr) - @sizeOf(usize));
	\\        const total_size = size_ptr.*;
	\\
	\\        const base_ptr: [*]u8 = @ptrFromInt(@intFromPtr(ptr) - size_storage_bytes);
	\\        const slice = base_ptr[0..total_size];
	\\        allocator.rawFree(slice, align_enum, @returnAddress());
	\\    }
	\\
	\\    /// Reallocate memory, copying existing data to the new allocation.
	\\    pub fn rocRealloc(roc_host: *RocHost, ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
	\\        const env: *RocEnv = @ptrCast(@alignCast(roc_host.env));
	\\        const allocator = env.allocator;
	\\
	\\        const min_alignment: usize = @max(alignment, @alignOf(usize));
	\\        const align_enum = std.mem.Alignment.fromByteUnits(min_alignment);
	\\        const size_storage_bytes = min_alignment;
	\\
	\\        // Read old size from metadata
	\\        const old_size_ptr: *const usize = @ptrFromInt(@intFromPtr(ptr) - @sizeOf(usize));
	\\        const old_total_size = old_size_ptr.*;
	\\        const old_base_ptr: [*]u8 = @ptrFromInt(@intFromPtr(ptr) - size_storage_bytes);
	\\
	\\        // Allocate new block
	\\        const new_total_size = std.math.add(usize, new_length, size_storage_bytes) catch {
	\\            env.roc_io.writeStderr("roc_realloc: out of memory\\n");
	\\            env.roc_io.onFatal();
	\\        };
	\\        const new_base_ptr = allocator.rawAlloc(new_total_size, align_enum, @returnAddress()) orelse {
	\\            env.roc_io.writeStderr("roc_realloc: out of memory\\n");
	\\            env.roc_io.onFatal();
	\\        };
	\\
	\\        // Copy old user data to new location
	\\        const old_user_data_size = old_total_size - size_storage_bytes;
	\\        const copy_size = @min(old_user_data_size, new_length);
	\\        const new_user_ptr: [*]u8 = @ptrFromInt(@intFromPtr(new_base_ptr) + size_storage_bytes);
	\\        const old_user_ptr: [*]const u8 = @ptrCast(ptr);
	\\        @memcpy(new_user_ptr[0..copy_size], old_user_ptr[0..copy_size]);
	\\
	\\        // Free old allocation
	\\        allocator.rawFree(old_base_ptr[0..old_total_size], align_enum, @returnAddress());
	\\
	\\        // Store new size and return user pointer
	\\        const new_size_ptr: *usize = @ptrFromInt(@intFromPtr(new_base_ptr) + size_storage_bytes - @sizeOf(usize));
	\\        new_size_ptr.* = new_total_size;
	\\        return new_user_ptr;
	\\    }
	\\};
	\\

## Generate the DefaultHandlers namespace
generate_default_handlers : Str
generate_default_handlers =
	\\/// Default handlers for dbg, expect-failed, and crash.
	\\///
	\\/// Routes output through `RocEnv.roc_io` for platform portability.
	\\pub const DefaultHandlers = struct {
	\\    /// Print a `dbg` expression to stderr.
	\\    pub fn rocDbg(roc_host: *RocHost, bytes: [*]const u8, len: usize) callconv(.c) void {
	\\        const env: *RocEnv = @ptrCast(@alignCast(roc_host.env));
	\\        env.roc_io.writeStderr("[ROC DBG] ");
	\\        env.roc_io.writeStderr(bytes[0..len]);
	\\        env.roc_io.writeStderr("\\n");
	\\    }
	\\
	\\    /// Print a failed `expect` to stderr.
	\\    pub fn rocExpectFailed(roc_host: *RocHost, bytes: [*]const u8, len: usize) callconv(.c) void {
	\\        const env: *RocEnv = @ptrCast(@alignCast(roc_host.env));
	\\        env.roc_io.writeStderr("[ROC EXPECT] ");
	\\        env.roc_io.writeStderr(bytes[0..len]);
	\\        env.roc_io.writeStderr("\\n");
	\\    }
	\\
	\\    /// Print a `crash` message to stderr and terminate.
	\\    pub fn rocCrashed(roc_host: *RocHost, bytes: [*]const u8, len: usize) callconv(.c) void {
	\\        const env: *RocEnv = @ptrCast(@alignCast(roc_host.env));
	\\        env.roc_io.writeStderr("[ROC CRASHED] ");
	\\        env.roc_io.writeStderr(bytes[0..len]);
	\\        env.roc_io.writeStderr("\\n");
	\\        env.roc_io.onFatal();
	\\    }
	\\};
	\\

## Generate the makeRocHost convenience function
generate_make_roc_host : Str
generate_make_roc_host =
	\\/// Create a host-internal helper context with default memory management and handlers.
	\\///
	\\/// This is only for helper functions in this generated file. It is not passed to
	\\/// compiled Roc code, which uses the direct symbol ABI declared above.
	\\///
	\\/// Example:
	\\/// ```zig
	\\/// var env = RocEnv{ .allocator = gpa.allocator(), .roc_io = RocIo.default() };
	\\/// var roc_host = makeRocHost(&env);
	\\/// ```
	\\pub fn makeRocHost(env: *RocEnv) RocHost {
	\\    return .{
	\\        .env = @ptrCast(env),
	\\        .roc_alloc = &DefaultAllocators.rocAlloc,
	\\        .roc_dealloc = &DefaultAllocators.rocDealloc,
	\\        .roc_realloc = &DefaultAllocators.rocRealloc,
	\\        .roc_dbg = &DefaultHandlers.rocDbg,
	\\        .roc_expect_failed = &DefaultHandlers.rocExpectFailed,
	\\        .roc_crashed = &DefaultHandlers.rocCrashed,
	\\    };
	\\}
	\\

# =============================================================================
# Entrypoint Declarations
# =============================================================================

generate_provided_decl : ProvidesEntry, TypeTable, List(Str), TypeNamePlan.PreferredNames -> Str
generate_provided_decl = |entry, type_table, duplicate_names, preferred_names| {
	match entry.exported {
		ProvidedProcedure(func) => {
			params = direct_param_list(type_table, duplicate_names, preferred_names, func.args)
			ret_zig = type_id_to_zig(type_table, duplicate_names, preferred_names, func.ret)
			misplaced = zig_arm32_provided_misplaced(type_table, func)
			if List.is_empty(misplaced.misplaced) {
				"/// Entrypoint: ${entry.name}\npub extern fn ${entry.ffi_symbol}(${params}) callconv(.c) ${ret_zig};\n\n"
			} else {
				# Declared lazily, so only a host that calls it from Zig gets the error.
				message = zig_arm32_error_message(
					"${entry.ffi_symbol} (${entry.name}): Zig 0.17 cannot call this Roc function on 32-bit Arm.",
					"It would pass",
					misplaced,
					|boxed| "Call this function from C instead, or pass ${boxed} in a Box in its Roc signature.",
				)
				"/// Entrypoint: ${entry.name}\n/// Zig 0.17 cannot call this function on 32-bit Arm: referring to it there\n/// is a compile error.\npub const ${entry.ffi_symbol} = if (zig_misplaces_arm32_args) @compileError(${message}) else struct {\n    extern fn ${entry.ffi_symbol}(${params}) callconv(.c) ${ret_zig};\n}.${entry.ffi_symbol};\n\n"
			}
		}
		ProvidedData(type_id) => {
			value_zig = type_id_to_zig(type_table, duplicate_names, preferred_names, type_id)
			"/// Static provided value: ${entry.name}\npub extern const ${entry.ffi_symbol}: ${value_zig};\n\n"
		}
	}
}

## Generate extern declarations for entrypoints from the provides clause.
generate_entrypoint_externs : List(ProvidesEntry), TypeTable, List(Str), TypeNamePlan.PreferredNames -> Str
generate_entrypoint_externs = |provides_list, type_table, duplicate_names, preferred_names| {
	if List.is_empty(provides_list) {
		return ""
	}

	var $result = "// Provided Symbols\n//\n// Roc exports these symbols from the app with their natural C ABI signatures.\n\n"

	for entry in provides_list {
		$result = Str.concat($result, generate_provided_decl(entry, type_table, duplicate_names, preferred_names))
	}

	$result
}

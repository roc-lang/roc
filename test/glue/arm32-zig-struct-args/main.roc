## Signatures Zig 0.17 passes off the C ABI on 32-bit Arm, each next to a near
## miss it passes correctly. The generated Zig must refuse exactly the first
## kind there.
##
## `info`, `name`, `root` and `symbol` are ordinary platform symbols. The
## generated Zig must not use those names itself, or it could not declare them.
platform "glue-arm32-zig-struct-args"
	requires {
		unused : {} -> {}
	}
	exposes [Calls]
	packages {}
	provides {
		"info": count_for_host,
		"name": count_for_host,
		"roc_named_first": named_first,
		"roc_named_result": named_result,
		"root": count_for_host,
		"symbol": count_for_host,
	}
	hosted {
		"roc_boxed": Calls.boxed!,
		"roc_dec_after_floats": Calls.dec_after_floats!,
		"roc_flat": Calls.flat!,
		"roc_four_then_named": Calls.four_then_named!,
		"roc_greet": Calls.greet!,
		"roc_i128_after_floats": Calls.i128_after_floats!,
		"roc_i128_after_u32": Calls.i128_after_u32!,
		"roc_large": Calls.large!,
		"roc_large_only": Calls.large_only!,
		"roc_named_only": Calls.named_only!,
		"roc_padded": Calls.padded!,
		"roc_then_u32": Calls.then_u32!,
		"roc_wide": Calls.wide!,
	}
	targets: {}

import Calls

## Affected: the result pointer takes r0, so the struct starts at r1.
named_result : Calls.Named -> Str
named_result = |named| named.name

## Unaffected: the struct starts at r0 and nothing follows it.
named_first : Calls.Named -> {}
named_first = |_| {}

count_for_host : U64 -> U64
count_for_host = |count| count

## Signatures Zig 0.17 passes off the C ABI on 32-bit Arm (Zig issue 37018),
## each next to a near miss it passes correctly. The generated Zig must refuse
## exactly the first kind on 32-bit Arm.
platform "glue-arm32-zig-struct-args"
	requires {
		unused : {} -> {}
	}
	exposes [Calls]
	packages {}
	provides {
		"roc_named_first": named_first,
		"roc_named_result": named_result,
	}
	hosted {
		"roc_boxed": Calls.boxed!,
		"roc_flat": Calls.flat!,
		"roc_four_then_named": Calls.four_then_named!,
		"roc_greet": Calls.greet!,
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

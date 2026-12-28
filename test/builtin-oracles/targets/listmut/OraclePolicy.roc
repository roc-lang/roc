## Lowering and specialization policy observed by builtin oracle allocation probes.
##
## The checked-in module holds the strict `--opt=speed` (LSS) defaults used by
## the PR CI gate. When `ci/builtin_oracles.py` runs under `--opt=dev`,
## `--opt=size`, or `--specialize=no`, it stages the target tree into the run
## directory and overwrites every `OraclePolicy.roc` to match
## `src/cli/lowering_policy.zig` and `src/cli/main.zig`.
OraclePolicy :: {}.{

	## True only for `--opt=speed` with LSS specialization.
	enforce_lss_budgets : Bool
	enforce_lss_budgets = Bool.True

	## Matches `lowering_policy.listInPlaceMapForOpt`: False under `--opt=dev`
	## with LSS (`--specialize=yes`), True otherwise.
	in_place_list_map : Bool
	in_place_list_map = Bool.True

	## Matches `lowering_policy.currentRuntimeSpecializationStrategy == .boxy`:
	## True under `--specialize=no` and under `--opt=dev` / `--opt=size` unless
	## `--specialize=yes` is explicitly given.
	boxy_closures : Bool
	boxy_closures = Bool.False

	## Matches `lowering_policy.devCapturePrefix`: 16 bytes for `--opt=dev`, 0 otherwise.
	dev_capture_prefix : U64
	dev_capture_prefix = 0

	## Mask an LSS call/byte count argument when `!enforce_lss_budgets`, passing
	## `0` to pure `judge` functions that still test synthetic mutant values strictly.
	measured_allocations : U64 -> U64
	measured_allocations = |count| count

	## Gate an LSS budget failure condition (`True` iff budget is exceeded AND
	## LSS budgets are enforced).
	lss_violated : Bool -> Bool
	lss_violated = |failed| failed

	## Gate an LSS budget pass condition (`True` iff within budget OR LSS
	## budgets are disabled).
	lss_ok : Bool -> Bool
	lss_ok = |ok| ok

	## Select between the strict LSS-budgeted value and the relaxed value.
	when_lss : a, a -> a
	when_lss = |strict, _| strict

	## Run a pure check only when LSS budgets are enforced.
	check_lss : ({} -> {}) -> {}
	check_lss = |action| action({})

	## Run an effectful check only when LSS budgets are enforced.
	check_lss! : ({} => {}) => {}
	check_lss! = |action!| action!({})

	## Select between two effectful actions based on `enforce_lss_budgets`.
	branch_lss! : ({} => a), ({} => a) => a
	branch_lss! = |strict!, _| strict!({})

	## True when `in_place_list_map` holds, or when the operation is not `List.map`.
	allows_in_place : Bool -> Bool
	allows_in_place = |_| Bool.True

	## Select between the `.boxy` value and the `.lss` value.
	when_boxy : a, a -> a
	when_boxy = |_, non_boxy| non_boxy

	## Run an effectful check only when closures are not heap-boxed (`.lss`).
	check_non_boxy! : ({} => {}) => {}
	check_non_boxy! = |action!| action!({})
}

platform ""
	requires {
		add_u128! : U128, U128 => U128,
		answer : I64,
		chain! : U64 => U64,
		check_data! : U64 => U8,
		main! : U8 => U8,
		make_box! : U64 => Box(List(U64)),
		mixed! : I16, U16, I32, {}, U64, U32, I64, U64, U8 => U64,
		round_dec! : Dec => Dec,
		round_f32! : F32 => F32,
		round_f64! : F64 => F64,
		round_packet! : Host.Packet => Host.Packet,
		round_small! : Host.Small => Host.Small,
		sub_i128! : I128, I128 => I128,
		take_box! : Box(List(U64)), U64 => Bool
	}
	exposes [Host]
	packages {}
	provides {
		"roc_mcu_add_u128": add_u128_for_host!,
		"roc_mcu_answer": answer_for_host,
		"roc_mcu_chain": chain_for_host!,
		"roc_mcu_check_data": check_data_for_host!,
		"roc_mcu_main": main_for_host!,
		"roc_mcu_make_box": make_box_for_host!,
		"roc_mcu_mixed": mixed_for_host!,
		"roc_mcu_round_dec": round_dec_for_host!,
		"roc_mcu_round_f32": round_f32_for_host!,
		"roc_mcu_round_f64": round_f64_for_host!,
		"roc_mcu_round_packet": round_packet_for_host!,
		"roc_mcu_round_small": round_small_for_host!,
		"roc_mcu_sub_i128": sub_i128_for_host!,
		"roc_mcu_take_box": take_box_for_host!,
		"roc_mcu_words": words_for_host,
		"roc_mcu_zero": zero_for_host,
	}
	hosted {
		"roc_mcu_adjust": Host.adjust!,
		"roc_mcu_chain_step": Host.chain_step!,
		"roc_mcu_echo_box": Host.echo_box!,
		"roc_mcu_echo_i128": Host.echo_i128!,
		"roc_mcu_echo_list": Host.echo_list!,
		"roc_mcu_echo_str": Host.echo_str!,
		"roc_mcu_echo_u128": Host.echo_u128!,
		"roc_mcu_host_mixed": Host.mixed!,
		"roc_mcu_host_round_dec": Host.round_dec!,
		"roc_mcu_host_round_f32": Host.round_f32!,
		"roc_mcu_host_round_f64": Host.round_f64!,
		"roc_mcu_host_round_packet": Host.round_packet!,
		"roc_mcu_host_round_small": Host.round_small!,
	}
	targets: {
		inputs_dir: "targets/",
		arm32cortexm0plus: {
			inputs: ["libconsumer.a", app, "memory.ld"],
			output: Exe,
		},
		arm32cortexm33: {
			inputs: ["libconsumer.a", app, "memory.ld"],
			output: Exe,
		},
		riscv32hazard3: {
			inputs: ["libconsumer.a", app, "memory.ld"],
			output: Exe,
		},
	}

import Host

answer_for_host : I64
answer_for_host = answer

words_for_host : List(U64)
words_for_host = [0x0123456789ABCDEF, 0xFEDCBA9876543210]

zero_for_host : U32
zero_for_host = 0

main_for_host! = main!

add_u128_for_host! = add_u128!

sub_i128_for_host! = sub_i128!

check_data_for_host! = check_data!

round_f32_for_host! = round_f32!

round_f64_for_host! = round_f64!

round_dec_for_host! = round_dec!

round_small_for_host! = round_small!

round_packet_for_host! = round_packet!

mixed_for_host! = mixed!

make_box_for_host! = make_box!

take_box_for_host! = take_box!

chain_for_host! = chain!

# Exercises zero-sized items (`List({})`), `List.keep_if_try` (`Ok` and mid-way
# `Err`), `List.sort_with` (`< 32`, `>= 32`, `>= 132`, and wide `> 96` bytes),
# and `List.update` over unique seamless slices (with `backup` held across
# post-operation heap allocations) so any double-free or stale slot under
# `--opt=speed` corrupts `backup` before it is printed.

main! = |args| {
	n = if List.len(args) > 100 0 else 7

	# 1. Zero-sized items (`List({})`) through proven in-place arms
	z1 = (List.repeat({}, n).drop_first(1).swap(0, 0) ?? []).keep_if(|_| True)
	z2 = [ {}, {}, {}, {} ].keep_if(|_| False)
	z3 = (List.repeat({}, n).drop_first(1).swap(0, 0) ?? []).keep_if_try(|_| Ok(True)) ?? []
	z4 = (List.repeat({}, n).drop_first(1).swap(0, 0) ?? []).sort_with(|_, _| Same)
	z5 = (List.repeat({}, n).drop_first(1).swap(0, 0) ?? []).update(1, |x| x) ?? []
	echo!("zst ${z1.len().to_str()} ${z2.len().to_str()} ${z3.len().to_str()} ${z4.len().to_str()} ${z5.len().to_str()}\n")

	# 2. `List.keep_if_try` Ok and mid-way Err
	var $ok_strs = List.with_capacity(n)
	for i in (0.U64).until(n) {
		word = if i % 2 == 0 "drop" else "keep"
		$ok_strs = $ok_strs.append("${word} try-ok string ${i.to_str()} padded out to stay on the heap")
	}
	backup_ok = List.concat($ok_strs, [])
	kept_ok = ($ok_strs.drop_first(1).swap(0, 0) ?? []).keep_if_try(|s| Ok(s.starts_with("keep"))) ?? []

	var $err_strs = List.with_capacity(n)
	for i in (0.U64).until(n) {
		tag = if i == 4 "stop" else if i % 2 == 0 "drop" else "keep"
		$err_strs = $err_strs.append("${tag} try-err string ${i.to_str()} padded out to stay on the heap")
	}
	backup_err = List.concat($err_strs, [])
	kept_err = ($err_strs.drop_first(1).swap(0, 0) ?? []).keep_if_try(|s| if s.starts_with("stop") Err("halted") else Ok(s.starts_with("keep")))

	# 3. `List.sort_with`: < 32 (insertion), >= 32 (quadsort), >= 132 (flux_sort), and wide (> 96 bytes)
	var $small = List.with_capacity(n)
	for i in (0.U64).until(n) {
		key = (n - 1) - i
		$small = $small.append({ key, text: "small ${key.to_str()} padded out to stay on the heap" })
	}
	backup_small = List.concat($small, [])
	sorted_small = ($small.drop_first(1).swap(0, 0) ?? []).sort_with(|a, b| a.key.order_relative_to(b.key))

	var $med = List.with_capacity(40)
	for i in (0.U64).until(40) {
		key = (39 - i) + 10
		$med = $med.append({ key, text: "med ${key.to_str()} padded out to stay on the heap" })
	}
	backup_med = List.concat($med, [])
	sorted_med = ($med.drop_first(1).swap(0, 0) ?? []).sort_with(|a, b| a.key.order_relative_to(b.key))

	var $large = List.with_capacity(140)
	for i in (0.U64).until(140) {
		key = (139 - i) + 100
		$large = $large.append({ key, text: "large ${key.to_str()} padded out to stay on the heap" })
	}
	backup_large = List.concat($large, [])
	sorted_large = ($large.drop_first(1).swap(0, 0) ?? []).sort_with(|a, b| a.key.order_relative_to(b.key))

	var $wide = List.with_capacity(n)
	for i in (0.U64).until(n) {
		key = (n - 1) - i
		$wide = $wide.append({
			key,
			k: "wide ${key.to_str()} padded out to stay on the heap",
			a: "extra a ${i.to_str()} padded out to stay on the heap",
			b: "extra b ${i.to_str()} padded out to stay on the heap",
			c: "extra c ${i.to_str()} padded out to stay on the heap",
			d: "extra d ${i.to_str()} padded out to stay on the heap",
		})
	}
	backup_wide = List.concat($wide, [])
	sorted_wide = ($wide.drop_first(1).swap(0, 0) ?? []).sort_with(|x, y| x.key.order_relative_to(y.key))

	# 4. `List.update` over a unique seamless slice
	var $upd_strs = List.with_capacity(n)
	for i in (0.U64).until(n) {
		$upd_strs = $upd_strs.append("upd string ${i.to_str()} padded out to stay on the heap")
	}
	backup_upd = List.concat($upd_strs, [])
	updated = ($upd_strs.drop_first(1).swap(0, 0) ?? []).update(1, |s| "${s} [edited]") ?? []

	var $fresh = []
	for j in (0.U64).until(200) {
		$fresh = $fresh.append("fresh string ${j.to_str()} built after slice ops, padded out")
	}

	echo!("ok ${kept_ok.len().to_str()} ${backup_ok.get(0) ?? ""} | ${backup_ok.get(3) ?? ""}\n")
	err_tag = match kept_err {
		Ok(_) => "unexpected"
		Err(msg) => msg
	}
	echo!("err ${err_tag} ${backup_err.get(4) ?? ""} | ${backup_err.get(3) ?? ""}\n")
	first_text = |list| match list.first() {
		Ok(item) => item.text
		Err(_) => ""
	}
	first_k = |list| match list.first() {
		Ok(item) => item.k
		Err(_) => ""
	}
	echo!("small ${first_text(sorted_small)} | ${first_text(backup_small)}\n")
	echo!("med ${sorted_med.len().to_str()} ${first_text(sorted_med)} | ${first_text(backup_med)}\n")
	echo!("large ${sorted_large.len().to_str()} ${first_text(sorted_large)} | ${first_text(backup_large)}\n")
	echo!("wide ${first_k(sorted_wide)} | ${first_k(backup_wide)}\n")
	echo!("upd ${updated.get(1) ?? ""} | ${backup_upd.get(2) ?? ""} ${$fresh.len().to_str()}\n")
	Ok({})
}

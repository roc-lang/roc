# META
~~~ini
description=F32/F64 arithmetic, comparisons, and F64 to I64 conversion in host-called functions
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

main : F64, F32, I64 -> I64
main = |x, y, n| {
    scaled = x * 2.5 - I64.to_f64(n) / 3.0
    narrowed = F32.to_f64(y * 1.5 + 0.25)
    total = if scaled > narrowed { scaled - narrowed } else { narrowed + scaled }
    F64.to_i64_wrap(total)
}
~~~
## platform.roc
~~~roc
platform ""
    requires {} { main : F64, F32, I64 -> I64 }
    exposes []
    packages {}
    provides { "roc_main": main_for_host }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

main_for_host : F64, F32, I64 -> I64
main_for_host = main
~~~
# MONO
~~~roc
# platform
main_for_host = <required>

# app
main = |x, y, n| {
	scaled = x * 2.5 - to_f64(n) / 3
	narrowed = to_f64(y * 1.5 + 0.25)
	total = if (scaled > narrowed) {
		scaled - narrowed
	} else {
		narrowed + scaled
	}
	to_i64_wrap(total)
}

~~~
# DEV OUTPUT
~~~ini
x64mac=ffd72f5f87e4eb636691cc9aeb74732c1e192cd6166ffbf6684ef95cb39db467
x64win=4e48f20235de2a79f0901d88805837ecf7ddc4544298ad4f655b932260b16fbe
x64mingw=4e48f20235de2a79f0901d88805837ecf7ddc4544298ad4f655b932260b16fbe
x64freebsd=cdb41a74066ab66018c7c209b3cd439049a9df862530d4b96084cd00a9cf7f7e
x64openbsd=609d23c1e55ea7b673947fe421e9cfb15c566c244f2d86607badd78c8168da66
x64netbsd=50311d0c439fb7246cdf9261a54ea649511dd85667e7b1e9f76394b67b51c380
x64musl=50311d0c439fb7246cdf9261a54ea649511dd85667e7b1e9f76394b67b51c380
x64glibc=50311d0c439fb7246cdf9261a54ea649511dd85667e7b1e9f76394b67b51c380
x64linux=50311d0c439fb7246cdf9261a54ea649511dd85667e7b1e9f76394b67b51c380
x64elf=50311d0c439fb7246cdf9261a54ea649511dd85667e7b1e9f76394b67b51c380
x64v1mac=ffd72f5f87e4eb636691cc9aeb74732c1e192cd6166ffbf6684ef95cb39db467
x64v1win=4e48f20235de2a79f0901d88805837ecf7ddc4544298ad4f655b932260b16fbe
x64v1mingw=4e48f20235de2a79f0901d88805837ecf7ddc4544298ad4f655b932260b16fbe
x64v1freebsd=cdb41a74066ab66018c7c209b3cd439049a9df862530d4b96084cd00a9cf7f7e
x64v1openbsd=609d23c1e55ea7b673947fe421e9cfb15c566c244f2d86607badd78c8168da66
x64v1netbsd=50311d0c439fb7246cdf9261a54ea649511dd85667e7b1e9f76394b67b51c380
x64v1musl=50311d0c439fb7246cdf9261a54ea649511dd85667e7b1e9f76394b67b51c380
x64v1glibc=50311d0c439fb7246cdf9261a54ea649511dd85667e7b1e9f76394b67b51c380
x64v1linux=50311d0c439fb7246cdf9261a54ea649511dd85667e7b1e9f76394b67b51c380
x64v1elf=50311d0c439fb7246cdf9261a54ea649511dd85667e7b1e9f76394b67b51c380
arm64mac=b7502502a893a68f77beb0b974db17af883d3ac11e63236f51ad41884c60b856
arm64win=a69b356cecc693a322d2435307e0013b3236b739b8ffb86ff241452c39742dec
arm64mingw=a69b356cecc693a322d2435307e0013b3236b739b8ffb86ff241452c39742dec
arm64linux=bb723db71b43f684488cc7167d26b4b52229cd602a16800b876efcf7095e68c7
arm64musl=bb723db71b43f684488cc7167d26b4b52229cd602a16800b876efcf7095e68c7
arm64glibc=bb723db71b43f684488cc7167d26b4b52229cd602a16800b876efcf7095e68c7
arm64v1win=a69b356cecc693a322d2435307e0013b3236b739b8ffb86ff241452c39742dec
arm64v1mingw=a69b356cecc693a322d2435307e0013b3236b739b8ffb86ff241452c39742dec
arm64v1linux=bb723db71b43f684488cc7167d26b4b52229cd602a16800b876efcf7095e68c7
arm64v1musl=bb723db71b43f684488cc7167d26b4b52229cd602a16800b876efcf7095e68c7
arm64v1glibc=bb723db71b43f684488cc7167d26b4b52229cd602a16800b876efcf7095e68c7
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

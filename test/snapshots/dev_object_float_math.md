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
x64mac=00ab2e016e58f1d3871622a0bbb472ae5a36d502fd8323d7873ecc95e719964c
x64win=545e7bb1ecbceae88ea15aef54011d83b644f47f260d61bd78a6446bb0ffef52
x64mingw=545e7bb1ecbceae88ea15aef54011d83b644f47f260d61bd78a6446bb0ffef52
x64freebsd=5c70d32e3cec5d7b045ed7f566dc123110b78d38282f4624b4c3ef2918a4506f
x64openbsd=f5c91cbd0721ce06759f643d2441db11f39a6e3163442a6cd323029b2569f529
x64netbsd=b53b808be2dff819a499c89b7705c075c8c5f10509a1df20107a470b21591825
x64musl=b53b808be2dff819a499c89b7705c075c8c5f10509a1df20107a470b21591825
x64glibc=b53b808be2dff819a499c89b7705c075c8c5f10509a1df20107a470b21591825
x64linux=b53b808be2dff819a499c89b7705c075c8c5f10509a1df20107a470b21591825
x64elf=b53b808be2dff819a499c89b7705c075c8c5f10509a1df20107a470b21591825
x64v1mac=00ab2e016e58f1d3871622a0bbb472ae5a36d502fd8323d7873ecc95e719964c
x64v1win=545e7bb1ecbceae88ea15aef54011d83b644f47f260d61bd78a6446bb0ffef52
x64v1mingw=545e7bb1ecbceae88ea15aef54011d83b644f47f260d61bd78a6446bb0ffef52
x64v1freebsd=5c70d32e3cec5d7b045ed7f566dc123110b78d38282f4624b4c3ef2918a4506f
x64v1openbsd=f5c91cbd0721ce06759f643d2441db11f39a6e3163442a6cd323029b2569f529
x64v1netbsd=b53b808be2dff819a499c89b7705c075c8c5f10509a1df20107a470b21591825
x64v1musl=b53b808be2dff819a499c89b7705c075c8c5f10509a1df20107a470b21591825
x64v1glibc=b53b808be2dff819a499c89b7705c075c8c5f10509a1df20107a470b21591825
x64v1linux=b53b808be2dff819a499c89b7705c075c8c5f10509a1df20107a470b21591825
x64v1elf=b53b808be2dff819a499c89b7705c075c8c5f10509a1df20107a470b21591825
arm64mac=ddaa3dd5bcf8b10b10cd5f6f527371a1408faae21b3f1107123bba9f5c46a0cf
arm64win=799b53afb40efb133189c513e251e24fa86b68b5c1c3038f8eb54d2c3a367331
arm64mingw=799b53afb40efb133189c513e251e24fa86b68b5c1c3038f8eb54d2c3a367331
arm64linux=a5171928dd99bbfad784f98580c4c361efaabb1886398ddaab4ea28d2896f5cc
arm64musl=a5171928dd99bbfad784f98580c4c361efaabb1886398ddaab4ea28d2896f5cc
arm64glibc=a5171928dd99bbfad784f98580c4c361efaabb1886398ddaab4ea28d2896f5cc
arm64v1win=799b53afb40efb133189c513e251e24fa86b68b5c1c3038f8eb54d2c3a367331
arm64v1mingw=799b53afb40efb133189c513e251e24fa86b68b5c1c3038f8eb54d2c3a367331
arm64v1linux=a5171928dd99bbfad784f98580c4c361efaabb1886398ddaab4ea28d2896f5cc
arm64v1musl=a5171928dd99bbfad784f98580c4c361efaabb1886398ddaab4ea28d2896f5cc
arm64v1glibc=a5171928dd99bbfad784f98580c4c361efaabb1886398ddaab4ea28d2896f5cc
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

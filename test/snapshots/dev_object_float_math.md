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
x64mac=8f97adc2cc9f244e9f51612f49667d1a588a4b0b8363e241230751a3989987cb
x64win=23f18dffab0cfbda0bc5220b1681022207ef12b0fb26f7a7c2bb9cd8e39eb35d
x64mingw=23f18dffab0cfbda0bc5220b1681022207ef12b0fb26f7a7c2bb9cd8e39eb35d
x64freebsd=0251b70bc1254ae7f4a92904cdc25e2dac52c7e4fa47f9416022e7bf351b5610
x64openbsd=340988a43ada7d471b176cfa4b6677661320cf4a96d79d4b2b9ec16068f0f62a
x64netbsd=98bc69327384c31bedbb7d33437fcd420c926f2ede94fbe295284591a6d6310d
x64musl=98bc69327384c31bedbb7d33437fcd420c926f2ede94fbe295284591a6d6310d
x64glibc=98bc69327384c31bedbb7d33437fcd420c926f2ede94fbe295284591a6d6310d
x64linux=98bc69327384c31bedbb7d33437fcd420c926f2ede94fbe295284591a6d6310d
x64elf=98bc69327384c31bedbb7d33437fcd420c926f2ede94fbe295284591a6d6310d
x64v1mac=8f97adc2cc9f244e9f51612f49667d1a588a4b0b8363e241230751a3989987cb
x64v1win=23f18dffab0cfbda0bc5220b1681022207ef12b0fb26f7a7c2bb9cd8e39eb35d
x64v1mingw=23f18dffab0cfbda0bc5220b1681022207ef12b0fb26f7a7c2bb9cd8e39eb35d
x64v1freebsd=0251b70bc1254ae7f4a92904cdc25e2dac52c7e4fa47f9416022e7bf351b5610
x64v1openbsd=340988a43ada7d471b176cfa4b6677661320cf4a96d79d4b2b9ec16068f0f62a
x64v1netbsd=98bc69327384c31bedbb7d33437fcd420c926f2ede94fbe295284591a6d6310d
x64v1musl=98bc69327384c31bedbb7d33437fcd420c926f2ede94fbe295284591a6d6310d
x64v1glibc=98bc69327384c31bedbb7d33437fcd420c926f2ede94fbe295284591a6d6310d
x64v1linux=98bc69327384c31bedbb7d33437fcd420c926f2ede94fbe295284591a6d6310d
x64v1elf=98bc69327384c31bedbb7d33437fcd420c926f2ede94fbe295284591a6d6310d
arm64mac=c786a03d472a87a95aedeb5c33183106a58b6cbb84d85eb746caddb9ed8ce686
arm64win=d3eb3b84615627c6ebec0a6dd107fb429ac424f55a086a900ce9240f1bd1c928
arm64mingw=d3eb3b84615627c6ebec0a6dd107fb429ac424f55a086a900ce9240f1bd1c928
arm64linux=63ee02a7314b387cf4e7edc51e9ebc60173e83a39ccf13d97f0020a5e04ddffe
arm64musl=63ee02a7314b387cf4e7edc51e9ebc60173e83a39ccf13d97f0020a5e04ddffe
arm64glibc=63ee02a7314b387cf4e7edc51e9ebc60173e83a39ccf13d97f0020a5e04ddffe
arm64v1win=d3eb3b84615627c6ebec0a6dd107fb429ac424f55a086a900ce9240f1bd1c928
arm64v1mingw=d3eb3b84615627c6ebec0a6dd107fb429ac424f55a086a900ce9240f1bd1c928
arm64v1linux=63ee02a7314b387cf4e7edc51e9ebc60173e83a39ccf13d97f0020a5e04ddffe
arm64v1musl=63ee02a7314b387cf4e7edc51e9ebc60173e83a39ccf13d97f0020a5e04ddffe
arm64v1glibc=63ee02a7314b387cf4e7edc51e9ebc60173e83a39ccf13d97f0020a5e04ddffe
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

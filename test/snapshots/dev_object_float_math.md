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
x64mac=67630c67c6dd4cffdd4ae38d30a25e5efd0feb051a0380a25838dcce08429f00
x64win=6b765770737825ba602efd6c8f89c7fcfe803bab56346c34bf80f64903574d22
x64mingw=6b765770737825ba602efd6c8f89c7fcfe803bab56346c34bf80f64903574d22
x64freebsd=f936610e67b67763bdba1f3a556723e8cb93b13c647b4bc75f48f00789a975ab
x64openbsd=6033f9c4bc3a178aa28f43bb64d1797d4e5913c31d24c44810b8d66a49fa0c0c
x64netbsd=2acdd27445f8099fbe33bf8802360b19412c1c17e0960a0c42e5634d77a96872
x64musl=2acdd27445f8099fbe33bf8802360b19412c1c17e0960a0c42e5634d77a96872
x64glibc=2acdd27445f8099fbe33bf8802360b19412c1c17e0960a0c42e5634d77a96872
x64linux=2acdd27445f8099fbe33bf8802360b19412c1c17e0960a0c42e5634d77a96872
x64elf=2acdd27445f8099fbe33bf8802360b19412c1c17e0960a0c42e5634d77a96872
x64v1mac=67630c67c6dd4cffdd4ae38d30a25e5efd0feb051a0380a25838dcce08429f00
x64v1win=6b765770737825ba602efd6c8f89c7fcfe803bab56346c34bf80f64903574d22
x64v1mingw=6b765770737825ba602efd6c8f89c7fcfe803bab56346c34bf80f64903574d22
x64v1freebsd=f936610e67b67763bdba1f3a556723e8cb93b13c647b4bc75f48f00789a975ab
x64v1openbsd=6033f9c4bc3a178aa28f43bb64d1797d4e5913c31d24c44810b8d66a49fa0c0c
x64v1netbsd=2acdd27445f8099fbe33bf8802360b19412c1c17e0960a0c42e5634d77a96872
x64v1musl=2acdd27445f8099fbe33bf8802360b19412c1c17e0960a0c42e5634d77a96872
x64v1glibc=2acdd27445f8099fbe33bf8802360b19412c1c17e0960a0c42e5634d77a96872
x64v1linux=2acdd27445f8099fbe33bf8802360b19412c1c17e0960a0c42e5634d77a96872
x64v1elf=2acdd27445f8099fbe33bf8802360b19412c1c17e0960a0c42e5634d77a96872
arm64mac=c902e200538972a8abc2735c50362eda5384e7266768148523dc17386fa1b21d
arm64win=0cb2ec4408283eff85ed19d1465bf57bd9eb680e90a6aea302d7add4949ff9a0
arm64mingw=0cb2ec4408283eff85ed19d1465bf57bd9eb680e90a6aea302d7add4949ff9a0
arm64linux=b79b0d82f4ad10fcc3975c83c74c6c85dcf15e10237d5ac81c7b6c433159d49b
arm64musl=b79b0d82f4ad10fcc3975c83c74c6c85dcf15e10237d5ac81c7b6c433159d49b
arm64glibc=b79b0d82f4ad10fcc3975c83c74c6c85dcf15e10237d5ac81c7b6c433159d49b
arm64v1win=0cb2ec4408283eff85ed19d1465bf57bd9eb680e90a6aea302d7add4949ff9a0
arm64v1mingw=0cb2ec4408283eff85ed19d1465bf57bd9eb680e90a6aea302d7add4949ff9a0
arm64v1linux=b79b0d82f4ad10fcc3975c83c74c6c85dcf15e10237d5ac81c7b6c433159d49b
arm64v1musl=b79b0d82f4ad10fcc3975c83c74c6c85dcf15e10237d5ac81c7b6c433159d49b
arm64v1glibc=b79b0d82f4ad10fcc3975c83c74c6c85dcf15e10237d5ac81c7b6c433159d49b
arm32linux=92a9ffd6b634afaf43e3b987d75ec23a56cd8e8cf358a06b5cdb9b5355c62f1c
arm32musl=92a9ffd6b634afaf43e3b987d75ec23a56cd8e8cf358a06b5cdb9b5355c62f1c
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

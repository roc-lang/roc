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
x64mac=e03a0ff669758674eb0dd7990ae5710b5b47981e4e27ede94c3bb37366f2c981
x64win=51c986d1e71cbc0402f29041a752dd30c310b98f348136b980cd44f002f972c2
x64mingw=51c986d1e71cbc0402f29041a752dd30c310b98f348136b980cd44f002f972c2
x64freebsd=7778a2b297e4b5cf534bd269704a72f54b84884aabde20219f1ab88c3406c307
x64openbsd=70c3add525522e66d3292dd89dbfd9a494062eda24ca45f0a1b82cbac92c664e
x64netbsd=7b166952ed2dc2b726e422b0eb455b90807949e4d6884bbc47c4f2d8cb78790d
x64musl=7b166952ed2dc2b726e422b0eb455b90807949e4d6884bbc47c4f2d8cb78790d
x64glibc=7b166952ed2dc2b726e422b0eb455b90807949e4d6884bbc47c4f2d8cb78790d
x64linux=7b166952ed2dc2b726e422b0eb455b90807949e4d6884bbc47c4f2d8cb78790d
x64elf=7b166952ed2dc2b726e422b0eb455b90807949e4d6884bbc47c4f2d8cb78790d
x64v1mac=e03a0ff669758674eb0dd7990ae5710b5b47981e4e27ede94c3bb37366f2c981
x64v1win=51c986d1e71cbc0402f29041a752dd30c310b98f348136b980cd44f002f972c2
x64v1mingw=51c986d1e71cbc0402f29041a752dd30c310b98f348136b980cd44f002f972c2
x64v1freebsd=7778a2b297e4b5cf534bd269704a72f54b84884aabde20219f1ab88c3406c307
x64v1openbsd=70c3add525522e66d3292dd89dbfd9a494062eda24ca45f0a1b82cbac92c664e
x64v1netbsd=7b166952ed2dc2b726e422b0eb455b90807949e4d6884bbc47c4f2d8cb78790d
x64v1musl=7b166952ed2dc2b726e422b0eb455b90807949e4d6884bbc47c4f2d8cb78790d
x64v1glibc=7b166952ed2dc2b726e422b0eb455b90807949e4d6884bbc47c4f2d8cb78790d
x64v1linux=7b166952ed2dc2b726e422b0eb455b90807949e4d6884bbc47c4f2d8cb78790d
x64v1elf=7b166952ed2dc2b726e422b0eb455b90807949e4d6884bbc47c4f2d8cb78790d
arm64mac=c0435cf563a9e8eb7dd86960509a1efbf085de27344dfad40b41b5093473a390
arm64win=9e208d9c73ec5b9d32a8be920f9a20b3120db56735d9fbb4e0faf0b66d6e395f
arm64mingw=9e208d9c73ec5b9d32a8be920f9a20b3120db56735d9fbb4e0faf0b66d6e395f
arm64linux=87f8404eb537adfb0414ed01404178ce2f1c437fdb479ace9d208aead47246dc
arm64musl=87f8404eb537adfb0414ed01404178ce2f1c437fdb479ace9d208aead47246dc
arm64glibc=87f8404eb537adfb0414ed01404178ce2f1c437fdb479ace9d208aead47246dc
arm64v1win=9e208d9c73ec5b9d32a8be920f9a20b3120db56735d9fbb4e0faf0b66d6e395f
arm64v1mingw=9e208d9c73ec5b9d32a8be920f9a20b3120db56735d9fbb4e0faf0b66d6e395f
arm64v1linux=87f8404eb537adfb0414ed01404178ce2f1c437fdb479ace9d208aead47246dc
arm64v1musl=87f8404eb537adfb0414ed01404178ce2f1c437fdb479ace9d208aead47246dc
arm64v1glibc=87f8404eb537adfb0414ed01404178ce2f1c437fdb479ace9d208aead47246dc
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

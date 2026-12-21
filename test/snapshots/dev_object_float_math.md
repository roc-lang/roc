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
x64mac=05951be8866cc07aebee53f31e3e6c14224dd315349c8f460cfca32220e110c9
x64win=52e31d704e3350af73afee374bc54acd3a26c605d36b72a6e0bc1cc32db38aed
x64mingw=52e31d704e3350af73afee374bc54acd3a26c605d36b72a6e0bc1cc32db38aed
x64freebsd=7a71a1bd9d32823c16c22b848630aa25e32819146b12727486aaec9ebda50701
x64openbsd=c009a94c48dba2734e947d5e2edfdba9062a55d82eb4ab45a0e9fefe0c935a22
x64netbsd=2cd622a2e00b900f3e0e9326d2873bdab4207c95a2ec04893fb427461cfae543
x64musl=2cd622a2e00b900f3e0e9326d2873bdab4207c95a2ec04893fb427461cfae543
x64glibc=2cd622a2e00b900f3e0e9326d2873bdab4207c95a2ec04893fb427461cfae543
x64linux=2cd622a2e00b900f3e0e9326d2873bdab4207c95a2ec04893fb427461cfae543
x64elf=2cd622a2e00b900f3e0e9326d2873bdab4207c95a2ec04893fb427461cfae543
x64v1mac=05951be8866cc07aebee53f31e3e6c14224dd315349c8f460cfca32220e110c9
x64v1win=52e31d704e3350af73afee374bc54acd3a26c605d36b72a6e0bc1cc32db38aed
x64v1mingw=52e31d704e3350af73afee374bc54acd3a26c605d36b72a6e0bc1cc32db38aed
x64v1freebsd=7a71a1bd9d32823c16c22b848630aa25e32819146b12727486aaec9ebda50701
x64v1openbsd=c009a94c48dba2734e947d5e2edfdba9062a55d82eb4ab45a0e9fefe0c935a22
x64v1netbsd=2cd622a2e00b900f3e0e9326d2873bdab4207c95a2ec04893fb427461cfae543
x64v1musl=2cd622a2e00b900f3e0e9326d2873bdab4207c95a2ec04893fb427461cfae543
x64v1glibc=2cd622a2e00b900f3e0e9326d2873bdab4207c95a2ec04893fb427461cfae543
x64v1linux=2cd622a2e00b900f3e0e9326d2873bdab4207c95a2ec04893fb427461cfae543
x64v1elf=2cd622a2e00b900f3e0e9326d2873bdab4207c95a2ec04893fb427461cfae543
arm64mac=13d6bcc9fa8312afcb1ec1ea06347ca46dbdbe920ff2b6886b104b0197d40d62
arm64win=f48479a748a572de205784cb07156bddcc0db3ddbde2701948ca9615739f7f32
arm64mingw=f48479a748a572de205784cb07156bddcc0db3ddbde2701948ca9615739f7f32
arm64linux=b094082a128ccadcad9deda6a0b897f018e44f32dc73b3cf27463f58965cda97
arm64musl=b094082a128ccadcad9deda6a0b897f018e44f32dc73b3cf27463f58965cda97
arm64glibc=b094082a128ccadcad9deda6a0b897f018e44f32dc73b3cf27463f58965cda97
arm64v1win=f48479a748a572de205784cb07156bddcc0db3ddbde2701948ca9615739f7f32
arm64v1mingw=f48479a748a572de205784cb07156bddcc0db3ddbde2701948ca9615739f7f32
arm64v1linux=b094082a128ccadcad9deda6a0b897f018e44f32dc73b3cf27463f58965cda97
arm64v1musl=b094082a128ccadcad9deda6a0b897f018e44f32dc73b3cf27463f58965cda97
arm64v1glibc=b094082a128ccadcad9deda6a0b897f018e44f32dc73b3cf27463f58965cda97
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

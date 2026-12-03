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
x64mac=a3dac923e887f85410c8eef2d5fd54d084034bf77ba7362227682f77ea58b135
x64win=d078ae058fc488c9ec6b7fbe8976cd8d17c783df163a9cbd49400ef54b62bdaa
x64mingw=d078ae058fc488c9ec6b7fbe8976cd8d17c783df163a9cbd49400ef54b62bdaa
x64freebsd=02dc687c07e314d6c8d4465e4805124570c2e7fceb1b3aa1a57f677f36f0ff13
x64openbsd=25004f66284cdea1c0085079df5d359f675036042c67226cdb79113c6e335668
x64netbsd=68f34018c2b724e7218484eb3e84ae775171af27e50174df0861475d1821e2d5
x64musl=68f34018c2b724e7218484eb3e84ae775171af27e50174df0861475d1821e2d5
x64glibc=68f34018c2b724e7218484eb3e84ae775171af27e50174df0861475d1821e2d5
x64linux=68f34018c2b724e7218484eb3e84ae775171af27e50174df0861475d1821e2d5
x64elf=68f34018c2b724e7218484eb3e84ae775171af27e50174df0861475d1821e2d5
x64v1mac=a3dac923e887f85410c8eef2d5fd54d084034bf77ba7362227682f77ea58b135
x64v1win=d078ae058fc488c9ec6b7fbe8976cd8d17c783df163a9cbd49400ef54b62bdaa
x64v1mingw=d078ae058fc488c9ec6b7fbe8976cd8d17c783df163a9cbd49400ef54b62bdaa
x64v1freebsd=02dc687c07e314d6c8d4465e4805124570c2e7fceb1b3aa1a57f677f36f0ff13
x64v1openbsd=25004f66284cdea1c0085079df5d359f675036042c67226cdb79113c6e335668
x64v1netbsd=68f34018c2b724e7218484eb3e84ae775171af27e50174df0861475d1821e2d5
x64v1musl=68f34018c2b724e7218484eb3e84ae775171af27e50174df0861475d1821e2d5
x64v1glibc=68f34018c2b724e7218484eb3e84ae775171af27e50174df0861475d1821e2d5
x64v1linux=68f34018c2b724e7218484eb3e84ae775171af27e50174df0861475d1821e2d5
x64v1elf=68f34018c2b724e7218484eb3e84ae775171af27e50174df0861475d1821e2d5
arm64mac=c9f0332c199dfde0a2b3daa1478bc3a20cb99bd870c876b4d951bd58cc8f4488
arm64win=1cff82da3c5ca2760adecb1526e29445f7498b50b1d84fcd285409879ad0956d
arm64mingw=1cff82da3c5ca2760adecb1526e29445f7498b50b1d84fcd285409879ad0956d
arm64linux=14007f9ef7a56d8dd58bd8954ca4ddee294f0b99eec4864ebf86d89b1f7961be
arm64musl=14007f9ef7a56d8dd58bd8954ca4ddee294f0b99eec4864ebf86d89b1f7961be
arm64glibc=14007f9ef7a56d8dd58bd8954ca4ddee294f0b99eec4864ebf86d89b1f7961be
arm64v1win=1cff82da3c5ca2760adecb1526e29445f7498b50b1d84fcd285409879ad0956d
arm64v1mingw=1cff82da3c5ca2760adecb1526e29445f7498b50b1d84fcd285409879ad0956d
arm64v1linux=14007f9ef7a56d8dd58bd8954ca4ddee294f0b99eec4864ebf86d89b1f7961be
arm64v1musl=14007f9ef7a56d8dd58bd8954ca4ddee294f0b99eec4864ebf86d89b1f7961be
arm64v1glibc=14007f9ef7a56d8dd58bd8954ca4ddee294f0b99eec4864ebf86d89b1f7961be
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

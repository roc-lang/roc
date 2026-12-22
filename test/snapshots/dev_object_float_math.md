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
x64mac=7fd204d37d0fa9dbb87b6a6939d0e671cfb2b4f2764d79a4499f43c5398276a9
x64win=8d1366629b0b405a6bbf7ba2b04fbecf1c2e081ede0987952cd75b1fb5d097cf
x64mingw=8d1366629b0b405a6bbf7ba2b04fbecf1c2e081ede0987952cd75b1fb5d097cf
x64freebsd=8b035bb52d570ff2fc5a7b02d884909e1d5fe582dd3564f18ba8df284ec2cfb9
x64openbsd=7350ce0b2c32892a501a0918f7236c63e9e7a859ca528f17ad13746ff4ef02e4
x64netbsd=53e17e8d8bd9da8bb9aa24960debe4d4e0fe58c2f8d2c69cb1299cd584262107
x64musl=53e17e8d8bd9da8bb9aa24960debe4d4e0fe58c2f8d2c69cb1299cd584262107
x64glibc=53e17e8d8bd9da8bb9aa24960debe4d4e0fe58c2f8d2c69cb1299cd584262107
x64linux=53e17e8d8bd9da8bb9aa24960debe4d4e0fe58c2f8d2c69cb1299cd584262107
x64elf=53e17e8d8bd9da8bb9aa24960debe4d4e0fe58c2f8d2c69cb1299cd584262107
x64v1mac=7fd204d37d0fa9dbb87b6a6939d0e671cfb2b4f2764d79a4499f43c5398276a9
x64v1win=8d1366629b0b405a6bbf7ba2b04fbecf1c2e081ede0987952cd75b1fb5d097cf
x64v1mingw=8d1366629b0b405a6bbf7ba2b04fbecf1c2e081ede0987952cd75b1fb5d097cf
x64v1freebsd=8b035bb52d570ff2fc5a7b02d884909e1d5fe582dd3564f18ba8df284ec2cfb9
x64v1openbsd=7350ce0b2c32892a501a0918f7236c63e9e7a859ca528f17ad13746ff4ef02e4
x64v1netbsd=53e17e8d8bd9da8bb9aa24960debe4d4e0fe58c2f8d2c69cb1299cd584262107
x64v1musl=53e17e8d8bd9da8bb9aa24960debe4d4e0fe58c2f8d2c69cb1299cd584262107
x64v1glibc=53e17e8d8bd9da8bb9aa24960debe4d4e0fe58c2f8d2c69cb1299cd584262107
x64v1linux=53e17e8d8bd9da8bb9aa24960debe4d4e0fe58c2f8d2c69cb1299cd584262107
x64v1elf=53e17e8d8bd9da8bb9aa24960debe4d4e0fe58c2f8d2c69cb1299cd584262107
arm64mac=90fd7630064ffc081731edaa9485f27f6e1f040ec45ce51718368005a55af71a
arm64win=ea3684ef5a847b7b9b494e2c19b6add006ddc18fb4fb500443af54252565aaaf
arm64mingw=ea3684ef5a847b7b9b494e2c19b6add006ddc18fb4fb500443af54252565aaaf
arm64linux=c1d9f6eb84c6e9de7bcd55c1fe3d23c98b3849c7b6b1a32e462c0d7a05222f0c
arm64musl=c1d9f6eb84c6e9de7bcd55c1fe3d23c98b3849c7b6b1a32e462c0d7a05222f0c
arm64glibc=c1d9f6eb84c6e9de7bcd55c1fe3d23c98b3849c7b6b1a32e462c0d7a05222f0c
arm64v1win=ea3684ef5a847b7b9b494e2c19b6add006ddc18fb4fb500443af54252565aaaf
arm64v1mingw=ea3684ef5a847b7b9b494e2c19b6add006ddc18fb4fb500443af54252565aaaf
arm64v1linux=c1d9f6eb84c6e9de7bcd55c1fe3d23c98b3849c7b6b1a32e462c0d7a05222f0c
arm64v1musl=c1d9f6eb84c6e9de7bcd55c1fe3d23c98b3849c7b6b1a32e462c0d7a05222f0c
arm64v1glibc=c1d9f6eb84c6e9de7bcd55c1fe3d23c98b3849c7b6b1a32e462c0d7a05222f0c
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

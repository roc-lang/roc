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
x64mac=12ecb0ee2fb12e58b07c791d26aa279ad2dd81898e784a667b96d0045ddaa835
x64win=eb8b78bff5a6c011f565999cca5f7de6d6b2e4b161bb928925765a6826ed7e53
x64mingw=eb8b78bff5a6c011f565999cca5f7de6d6b2e4b161bb928925765a6826ed7e53
x64freebsd=2ecfb1dba36d5f24b2a13df7a2424c160ddaef37f2d853ae00eacd63ae0f6d2d
x64openbsd=21656232557f27ad85781924a32c9642603ffb45a70fc248f3b7d0212facf562
x64netbsd=d7d3f093b398f490147136063b05338e8b9eee4d62e30230301c1fd6dd04f57b
x64musl=d7d3f093b398f490147136063b05338e8b9eee4d62e30230301c1fd6dd04f57b
x64glibc=d7d3f093b398f490147136063b05338e8b9eee4d62e30230301c1fd6dd04f57b
x64linux=d7d3f093b398f490147136063b05338e8b9eee4d62e30230301c1fd6dd04f57b
x64elf=d7d3f093b398f490147136063b05338e8b9eee4d62e30230301c1fd6dd04f57b
x64v1mac=12ecb0ee2fb12e58b07c791d26aa279ad2dd81898e784a667b96d0045ddaa835
x64v1win=eb8b78bff5a6c011f565999cca5f7de6d6b2e4b161bb928925765a6826ed7e53
x64v1mingw=eb8b78bff5a6c011f565999cca5f7de6d6b2e4b161bb928925765a6826ed7e53
x64v1freebsd=2ecfb1dba36d5f24b2a13df7a2424c160ddaef37f2d853ae00eacd63ae0f6d2d
x64v1openbsd=21656232557f27ad85781924a32c9642603ffb45a70fc248f3b7d0212facf562
x64v1netbsd=d7d3f093b398f490147136063b05338e8b9eee4d62e30230301c1fd6dd04f57b
x64v1musl=d7d3f093b398f490147136063b05338e8b9eee4d62e30230301c1fd6dd04f57b
x64v1glibc=d7d3f093b398f490147136063b05338e8b9eee4d62e30230301c1fd6dd04f57b
x64v1linux=d7d3f093b398f490147136063b05338e8b9eee4d62e30230301c1fd6dd04f57b
x64v1elf=d7d3f093b398f490147136063b05338e8b9eee4d62e30230301c1fd6dd04f57b
arm64mac=cf652a43a704f55760e847bd4f7f96df6191f0fce319815b370a5b941d477782
arm64win=0940748527691a41171e8ce77ebaf18ce812337f46d653c816d8280b219f09b5
arm64mingw=0940748527691a41171e8ce77ebaf18ce812337f46d653c816d8280b219f09b5
arm64linux=d972a5ff68b915bf74ffa66abfd06392d1861fcc758e9556a4c1cbd8d3037147
arm64musl=d972a5ff68b915bf74ffa66abfd06392d1861fcc758e9556a4c1cbd8d3037147
arm64glibc=d972a5ff68b915bf74ffa66abfd06392d1861fcc758e9556a4c1cbd8d3037147
arm64v1win=0940748527691a41171e8ce77ebaf18ce812337f46d653c816d8280b219f09b5
arm64v1mingw=0940748527691a41171e8ce77ebaf18ce812337f46d653c816d8280b219f09b5
arm64v1linux=d972a5ff68b915bf74ffa66abfd06392d1861fcc758e9556a4c1cbd8d3037147
arm64v1musl=d972a5ff68b915bf74ffa66abfd06392d1861fcc758e9556a4c1cbd8d3037147
arm64v1glibc=d972a5ff68b915bf74ffa66abfd06392d1861fcc758e9556a4c1cbd8d3037147
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

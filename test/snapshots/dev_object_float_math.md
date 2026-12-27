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
x64mac=b861f58858b5cf6ecc705a5e119400790a6ac68cc999e8a4c6c7808bef6098fb
x64win=1d952949c8a6f2922441ec58db0e863508924cb4c6a2389dfdb32864215e7a50
x64mingw=1d952949c8a6f2922441ec58db0e863508924cb4c6a2389dfdb32864215e7a50
x64freebsd=4b735b6ba7ba6001b2290e9c630b354a8d98300ec57f1561dc412c238a939682
x64openbsd=f59937c43ac639f8308af7a387029eab68b64b15e557beaa3781de3092e82560
x64netbsd=602b293c42fc9dc8fd46a4be7ba99f4d7e75e127ceaa44c09e4ec9611b2944bb
x64musl=602b293c42fc9dc8fd46a4be7ba99f4d7e75e127ceaa44c09e4ec9611b2944bb
x64glibc=602b293c42fc9dc8fd46a4be7ba99f4d7e75e127ceaa44c09e4ec9611b2944bb
x64linux=602b293c42fc9dc8fd46a4be7ba99f4d7e75e127ceaa44c09e4ec9611b2944bb
x64elf=602b293c42fc9dc8fd46a4be7ba99f4d7e75e127ceaa44c09e4ec9611b2944bb
x64v1mac=b861f58858b5cf6ecc705a5e119400790a6ac68cc999e8a4c6c7808bef6098fb
x64v1win=1d952949c8a6f2922441ec58db0e863508924cb4c6a2389dfdb32864215e7a50
x64v1mingw=1d952949c8a6f2922441ec58db0e863508924cb4c6a2389dfdb32864215e7a50
x64v1freebsd=4b735b6ba7ba6001b2290e9c630b354a8d98300ec57f1561dc412c238a939682
x64v1openbsd=f59937c43ac639f8308af7a387029eab68b64b15e557beaa3781de3092e82560
x64v1netbsd=602b293c42fc9dc8fd46a4be7ba99f4d7e75e127ceaa44c09e4ec9611b2944bb
x64v1musl=602b293c42fc9dc8fd46a4be7ba99f4d7e75e127ceaa44c09e4ec9611b2944bb
x64v1glibc=602b293c42fc9dc8fd46a4be7ba99f4d7e75e127ceaa44c09e4ec9611b2944bb
x64v1linux=602b293c42fc9dc8fd46a4be7ba99f4d7e75e127ceaa44c09e4ec9611b2944bb
x64v1elf=602b293c42fc9dc8fd46a4be7ba99f4d7e75e127ceaa44c09e4ec9611b2944bb
arm64mac=9e3eee410b01d2c558370a643f3eff473028ff95bc4a0a1918edaedb41d23f89
arm64win=f3c619cbb1ddb84e5b838ca5e3a86870ca1012cea92902404644000677ae547a
arm64mingw=f3c619cbb1ddb84e5b838ca5e3a86870ca1012cea92902404644000677ae547a
arm64linux=39316072147cd2a88d0e62c3dfeec1ef592ed6dd95fa0751eeda9bfcc2af2dbe
arm64musl=39316072147cd2a88d0e62c3dfeec1ef592ed6dd95fa0751eeda9bfcc2af2dbe
arm64glibc=39316072147cd2a88d0e62c3dfeec1ef592ed6dd95fa0751eeda9bfcc2af2dbe
arm64v1win=f3c619cbb1ddb84e5b838ca5e3a86870ca1012cea92902404644000677ae547a
arm64v1mingw=f3c619cbb1ddb84e5b838ca5e3a86870ca1012cea92902404644000677ae547a
arm64v1linux=39316072147cd2a88d0e62c3dfeec1ef592ed6dd95fa0751eeda9bfcc2af2dbe
arm64v1musl=39316072147cd2a88d0e62c3dfeec1ef592ed6dd95fa0751eeda9bfcc2af2dbe
arm64v1glibc=39316072147cd2a88d0e62c3dfeec1ef592ed6dd95fa0751eeda9bfcc2af2dbe
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

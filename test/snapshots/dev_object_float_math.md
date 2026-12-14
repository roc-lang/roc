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
x64mac=52642a1281a6a37b0478abe76ccb57367bfe78a4c07248bd51ab70d8d241fe18
x64win=3c2ab1bc83e2669ea67e2c011f162b549a3beb2d433b72214ed56cbbb233fd57
x64mingw=3c2ab1bc83e2669ea67e2c011f162b549a3beb2d433b72214ed56cbbb233fd57
x64freebsd=1e0bd2c68be22071dc4c5e76a445acb83837c9b3a9e494e13fc85577e692eaa4
x64openbsd=82e06c111fcad2c8d4a8388c62b8d3866cb7a8116970a645e28d5611e7e799f5
x64netbsd=328776ef709134dfd8b14b8975b30555d4c845b22d972b72040aec21f6bf4435
x64musl=328776ef709134dfd8b14b8975b30555d4c845b22d972b72040aec21f6bf4435
x64glibc=328776ef709134dfd8b14b8975b30555d4c845b22d972b72040aec21f6bf4435
x64linux=328776ef709134dfd8b14b8975b30555d4c845b22d972b72040aec21f6bf4435
x64elf=328776ef709134dfd8b14b8975b30555d4c845b22d972b72040aec21f6bf4435
x64v1mac=52642a1281a6a37b0478abe76ccb57367bfe78a4c07248bd51ab70d8d241fe18
x64v1win=3c2ab1bc83e2669ea67e2c011f162b549a3beb2d433b72214ed56cbbb233fd57
x64v1mingw=3c2ab1bc83e2669ea67e2c011f162b549a3beb2d433b72214ed56cbbb233fd57
x64v1freebsd=1e0bd2c68be22071dc4c5e76a445acb83837c9b3a9e494e13fc85577e692eaa4
x64v1openbsd=82e06c111fcad2c8d4a8388c62b8d3866cb7a8116970a645e28d5611e7e799f5
x64v1netbsd=328776ef709134dfd8b14b8975b30555d4c845b22d972b72040aec21f6bf4435
x64v1musl=328776ef709134dfd8b14b8975b30555d4c845b22d972b72040aec21f6bf4435
x64v1glibc=328776ef709134dfd8b14b8975b30555d4c845b22d972b72040aec21f6bf4435
x64v1linux=328776ef709134dfd8b14b8975b30555d4c845b22d972b72040aec21f6bf4435
x64v1elf=328776ef709134dfd8b14b8975b30555d4c845b22d972b72040aec21f6bf4435
arm64mac=6c8c83a63a422c003846a4033edc8659fd2d855b384d8f233dd77fdfd302bbd5
arm64win=d15c5df93aabd6d53a110d0636b2d444530f564d14b555f4157b7da0fd83052d
arm64mingw=d15c5df93aabd6d53a110d0636b2d444530f564d14b555f4157b7da0fd83052d
arm64linux=9ae684d2d09169d5fe6f6f08f1385c09036f6ca987c0d7f127db5e801c5e981e
arm64musl=9ae684d2d09169d5fe6f6f08f1385c09036f6ca987c0d7f127db5e801c5e981e
arm64glibc=9ae684d2d09169d5fe6f6f08f1385c09036f6ca987c0d7f127db5e801c5e981e
arm64v1win=d15c5df93aabd6d53a110d0636b2d444530f564d14b555f4157b7da0fd83052d
arm64v1mingw=d15c5df93aabd6d53a110d0636b2d444530f564d14b555f4157b7da0fd83052d
arm64v1linux=9ae684d2d09169d5fe6f6f08f1385c09036f6ca987c0d7f127db5e801c5e981e
arm64v1musl=9ae684d2d09169d5fe6f6f08f1385c09036f6ca987c0d7f127db5e801c5e981e
arm64v1glibc=9ae684d2d09169d5fe6f6f08f1385c09036f6ca987c0d7f127db5e801c5e981e
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

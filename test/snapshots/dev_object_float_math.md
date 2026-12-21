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
x64mac=c840de113b96b69b3d6798b54477e63f144f73d0a633457f833274c9ef83ce4e
x64win=0444f15d6fbc9a50443056e8db7c8339ba73bf4d807e726b3f568d02757e5c35
x64mingw=0444f15d6fbc9a50443056e8db7c8339ba73bf4d807e726b3f568d02757e5c35
x64freebsd=8a1ee162a870b38c72bf4acd0365aef32e1a6c7d193106ec613db82625693b1c
x64openbsd=ff75b3a8d96da8127879940c32593a0b8d3beff2bc526247f9aa2f9aa31be891
x64netbsd=e7d94c7ff123fb97bc913ea1d40000cfd20337db9faefec3ca90dbdf35ff997a
x64musl=e7d94c7ff123fb97bc913ea1d40000cfd20337db9faefec3ca90dbdf35ff997a
x64glibc=e7d94c7ff123fb97bc913ea1d40000cfd20337db9faefec3ca90dbdf35ff997a
x64linux=e7d94c7ff123fb97bc913ea1d40000cfd20337db9faefec3ca90dbdf35ff997a
x64elf=e7d94c7ff123fb97bc913ea1d40000cfd20337db9faefec3ca90dbdf35ff997a
x64v1mac=c840de113b96b69b3d6798b54477e63f144f73d0a633457f833274c9ef83ce4e
x64v1win=0444f15d6fbc9a50443056e8db7c8339ba73bf4d807e726b3f568d02757e5c35
x64v1mingw=0444f15d6fbc9a50443056e8db7c8339ba73bf4d807e726b3f568d02757e5c35
x64v1freebsd=8a1ee162a870b38c72bf4acd0365aef32e1a6c7d193106ec613db82625693b1c
x64v1openbsd=ff75b3a8d96da8127879940c32593a0b8d3beff2bc526247f9aa2f9aa31be891
x64v1netbsd=e7d94c7ff123fb97bc913ea1d40000cfd20337db9faefec3ca90dbdf35ff997a
x64v1musl=e7d94c7ff123fb97bc913ea1d40000cfd20337db9faefec3ca90dbdf35ff997a
x64v1glibc=e7d94c7ff123fb97bc913ea1d40000cfd20337db9faefec3ca90dbdf35ff997a
x64v1linux=e7d94c7ff123fb97bc913ea1d40000cfd20337db9faefec3ca90dbdf35ff997a
x64v1elf=e7d94c7ff123fb97bc913ea1d40000cfd20337db9faefec3ca90dbdf35ff997a
arm64mac=949695e9d20e5bde696c2797b6f3a3eec934ee33a529e9dd87035ddafe29d955
arm64win=6f971a3307529d1b6e214488d56589790aab72ba013e5848f16aaeef0689a6ad
arm64mingw=6f971a3307529d1b6e214488d56589790aab72ba013e5848f16aaeef0689a6ad
arm64linux=c32d997ab27009f643bffd4b910a879f9d49e67e648f6bfbbe370e0ffe8bc7c8
arm64musl=c32d997ab27009f643bffd4b910a879f9d49e67e648f6bfbbe370e0ffe8bc7c8
arm64glibc=c32d997ab27009f643bffd4b910a879f9d49e67e648f6bfbbe370e0ffe8bc7c8
arm64v1win=6f971a3307529d1b6e214488d56589790aab72ba013e5848f16aaeef0689a6ad
arm64v1mingw=6f971a3307529d1b6e214488d56589790aab72ba013e5848f16aaeef0689a6ad
arm64v1linux=c32d997ab27009f643bffd4b910a879f9d49e67e648f6bfbbe370e0ffe8bc7c8
arm64v1musl=c32d997ab27009f643bffd4b910a879f9d49e67e648f6bfbbe370e0ffe8bc7c8
arm64v1glibc=c32d997ab27009f643bffd4b910a879f9d49e67e648f6bfbbe370e0ffe8bc7c8
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

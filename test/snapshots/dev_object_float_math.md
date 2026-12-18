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
x64mac=8050c374ff45f4ef8884d04b3ab562c0eda43f26e18b4d2e6445dd288235658b
x64win=3e273c75db45826e5926de1f7ed58022ce502b362f7d3143e4ebd6ba31d99e31
x64mingw=3e273c75db45826e5926de1f7ed58022ce502b362f7d3143e4ebd6ba31d99e31
x64freebsd=1a50d592018c3951546ea3704502f91d4deb60f553bd1cdd66f5ae29bbb003a7
x64openbsd=ebf2a050b701dfdd0308ebaba456e5c08003c72e2843764936ba36c1d2b138e5
x64netbsd=f9f06880c05c64bd89b1176ad0abedc8b0260a3ac1d9d686bcc3017b9e86ac0d
x64musl=f9f06880c05c64bd89b1176ad0abedc8b0260a3ac1d9d686bcc3017b9e86ac0d
x64glibc=f9f06880c05c64bd89b1176ad0abedc8b0260a3ac1d9d686bcc3017b9e86ac0d
x64linux=f9f06880c05c64bd89b1176ad0abedc8b0260a3ac1d9d686bcc3017b9e86ac0d
x64elf=f9f06880c05c64bd89b1176ad0abedc8b0260a3ac1d9d686bcc3017b9e86ac0d
x64v1mac=8050c374ff45f4ef8884d04b3ab562c0eda43f26e18b4d2e6445dd288235658b
x64v1win=3e273c75db45826e5926de1f7ed58022ce502b362f7d3143e4ebd6ba31d99e31
x64v1mingw=3e273c75db45826e5926de1f7ed58022ce502b362f7d3143e4ebd6ba31d99e31
x64v1freebsd=1a50d592018c3951546ea3704502f91d4deb60f553bd1cdd66f5ae29bbb003a7
x64v1openbsd=ebf2a050b701dfdd0308ebaba456e5c08003c72e2843764936ba36c1d2b138e5
x64v1netbsd=f9f06880c05c64bd89b1176ad0abedc8b0260a3ac1d9d686bcc3017b9e86ac0d
x64v1musl=f9f06880c05c64bd89b1176ad0abedc8b0260a3ac1d9d686bcc3017b9e86ac0d
x64v1glibc=f9f06880c05c64bd89b1176ad0abedc8b0260a3ac1d9d686bcc3017b9e86ac0d
x64v1linux=f9f06880c05c64bd89b1176ad0abedc8b0260a3ac1d9d686bcc3017b9e86ac0d
x64v1elf=f9f06880c05c64bd89b1176ad0abedc8b0260a3ac1d9d686bcc3017b9e86ac0d
arm64mac=6dd0fdfd571a816ff15dc0df1ce6c92286496f7e87648f229835c0cf7db00e9b
arm64win=782048282b41304666c4327a4f1aac002b97fa0a84c0fbe1e99244878fdca400
arm64mingw=782048282b41304666c4327a4f1aac002b97fa0a84c0fbe1e99244878fdca400
arm64linux=02c427c398592b521ef8c859da27c343d9d245b16493dff314010d228a9e37bd
arm64musl=02c427c398592b521ef8c859da27c343d9d245b16493dff314010d228a9e37bd
arm64glibc=02c427c398592b521ef8c859da27c343d9d245b16493dff314010d228a9e37bd
arm64v1win=782048282b41304666c4327a4f1aac002b97fa0a84c0fbe1e99244878fdca400
arm64v1mingw=782048282b41304666c4327a4f1aac002b97fa0a84c0fbe1e99244878fdca400
arm64v1linux=02c427c398592b521ef8c859da27c343d9d245b16493dff314010d228a9e37bd
arm64v1musl=02c427c398592b521ef8c859da27c343d9d245b16493dff314010d228a9e37bd
arm64v1glibc=02c427c398592b521ef8c859da27c343d9d245b16493dff314010d228a9e37bd
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

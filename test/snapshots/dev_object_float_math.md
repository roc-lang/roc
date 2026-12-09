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
x64mac=f57eaa05ed1344e549c481745677d1ce3b3bb1dadba5e4774f9ba33a25ae3c12
x64win=326c4af5dad13fc208fdceaaf78f51427e2c8eda3d6f92259984562ad0af0347
x64mingw=326c4af5dad13fc208fdceaaf78f51427e2c8eda3d6f92259984562ad0af0347
x64freebsd=85b2305cccb8b948fe265e37cfd446fd8cbc549f89327711fdba6af39f985de7
x64openbsd=573f7aad15e02f87a9614c2cf79e1574cc07ffa44aa186dbf567305e3f745885
x64netbsd=35a96026971ad2c6bff4b23dde39e31811d93f510958aed48a26e19a51687752
x64musl=35a96026971ad2c6bff4b23dde39e31811d93f510958aed48a26e19a51687752
x64glibc=35a96026971ad2c6bff4b23dde39e31811d93f510958aed48a26e19a51687752
x64linux=35a96026971ad2c6bff4b23dde39e31811d93f510958aed48a26e19a51687752
x64elf=35a96026971ad2c6bff4b23dde39e31811d93f510958aed48a26e19a51687752
x64v1mac=f57eaa05ed1344e549c481745677d1ce3b3bb1dadba5e4774f9ba33a25ae3c12
x64v1win=326c4af5dad13fc208fdceaaf78f51427e2c8eda3d6f92259984562ad0af0347
x64v1mingw=326c4af5dad13fc208fdceaaf78f51427e2c8eda3d6f92259984562ad0af0347
x64v1freebsd=85b2305cccb8b948fe265e37cfd446fd8cbc549f89327711fdba6af39f985de7
x64v1openbsd=573f7aad15e02f87a9614c2cf79e1574cc07ffa44aa186dbf567305e3f745885
x64v1netbsd=35a96026971ad2c6bff4b23dde39e31811d93f510958aed48a26e19a51687752
x64v1musl=35a96026971ad2c6bff4b23dde39e31811d93f510958aed48a26e19a51687752
x64v1glibc=35a96026971ad2c6bff4b23dde39e31811d93f510958aed48a26e19a51687752
x64v1linux=35a96026971ad2c6bff4b23dde39e31811d93f510958aed48a26e19a51687752
x64v1elf=35a96026971ad2c6bff4b23dde39e31811d93f510958aed48a26e19a51687752
arm64mac=d0277473394da684fe65f1ca028a556f69a804868e535504b58a2f45dc544fc9
arm64win=c3d8bb33d55e41a1a7518b3ecf23fa0aed8e011bfbe869c3dfdf95b53bd529bd
arm64mingw=c3d8bb33d55e41a1a7518b3ecf23fa0aed8e011bfbe869c3dfdf95b53bd529bd
arm64linux=99a04f70384135c999ffd602095f8c450c2308c264771ea1dcfb522f127af247
arm64musl=99a04f70384135c999ffd602095f8c450c2308c264771ea1dcfb522f127af247
arm64glibc=99a04f70384135c999ffd602095f8c450c2308c264771ea1dcfb522f127af247
arm64v1win=c3d8bb33d55e41a1a7518b3ecf23fa0aed8e011bfbe869c3dfdf95b53bd529bd
arm64v1mingw=c3d8bb33d55e41a1a7518b3ecf23fa0aed8e011bfbe869c3dfdf95b53bd529bd
arm64v1linux=99a04f70384135c999ffd602095f8c450c2308c264771ea1dcfb522f127af247
arm64v1musl=99a04f70384135c999ffd602095f8c450c2308c264771ea1dcfb522f127af247
arm64v1glibc=99a04f70384135c999ffd602095f8c450c2308c264771ea1dcfb522f127af247
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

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
x64mac=537780aa5bd12b867965d963bdcd52e84d3fd581fbed64ab67aee41d0a60c9e3
x64win=95061084ab913f1b06705aa97912877153253a64df5114c4bd4972ef17a53c1d
x64mingw=95061084ab913f1b06705aa97912877153253a64df5114c4bd4972ef17a53c1d
x64freebsd=6e91cc102586b4829b63fb54a99185c0a9487806745ac98f02ca644d676bdf96
x64openbsd=ad33c0c6c8c63ee2a1608b3256b887ab0bc6f7044bc1db22e4371cf4336c880d
x64netbsd=02706519cf7d1080a664bd6b6460625354586560139684d5356aa7ddcdf732b1
x64musl=02706519cf7d1080a664bd6b6460625354586560139684d5356aa7ddcdf732b1
x64glibc=02706519cf7d1080a664bd6b6460625354586560139684d5356aa7ddcdf732b1
x64linux=02706519cf7d1080a664bd6b6460625354586560139684d5356aa7ddcdf732b1
x64elf=02706519cf7d1080a664bd6b6460625354586560139684d5356aa7ddcdf732b1
x64v1mac=537780aa5bd12b867965d963bdcd52e84d3fd581fbed64ab67aee41d0a60c9e3
x64v1win=95061084ab913f1b06705aa97912877153253a64df5114c4bd4972ef17a53c1d
x64v1mingw=95061084ab913f1b06705aa97912877153253a64df5114c4bd4972ef17a53c1d
x64v1freebsd=6e91cc102586b4829b63fb54a99185c0a9487806745ac98f02ca644d676bdf96
x64v1openbsd=ad33c0c6c8c63ee2a1608b3256b887ab0bc6f7044bc1db22e4371cf4336c880d
x64v1netbsd=02706519cf7d1080a664bd6b6460625354586560139684d5356aa7ddcdf732b1
x64v1musl=02706519cf7d1080a664bd6b6460625354586560139684d5356aa7ddcdf732b1
x64v1glibc=02706519cf7d1080a664bd6b6460625354586560139684d5356aa7ddcdf732b1
x64v1linux=02706519cf7d1080a664bd6b6460625354586560139684d5356aa7ddcdf732b1
x64v1elf=02706519cf7d1080a664bd6b6460625354586560139684d5356aa7ddcdf732b1
arm64mac=482b9832ca99dc4fb34cfc1804fcafa18bf38c0ebd8fdff35363fb7152f99fcb
arm64win=842aa7653c09860600e1da6567518bbf4c1b94a242c5a6fbb5497293bcec23b6
arm64mingw=842aa7653c09860600e1da6567518bbf4c1b94a242c5a6fbb5497293bcec23b6
arm64linux=f824af4d754049ad46c0c691a3730b0b973e2340e38fce1b6ccb18d804e6aefe
arm64musl=f824af4d754049ad46c0c691a3730b0b973e2340e38fce1b6ccb18d804e6aefe
arm64glibc=f824af4d754049ad46c0c691a3730b0b973e2340e38fce1b6ccb18d804e6aefe
arm64v1win=842aa7653c09860600e1da6567518bbf4c1b94a242c5a6fbb5497293bcec23b6
arm64v1mingw=842aa7653c09860600e1da6567518bbf4c1b94a242c5a6fbb5497293bcec23b6
arm64v1linux=f824af4d754049ad46c0c691a3730b0b973e2340e38fce1b6ccb18d804e6aefe
arm64v1musl=f824af4d754049ad46c0c691a3730b0b973e2340e38fce1b6ccb18d804e6aefe
arm64v1glibc=f824af4d754049ad46c0c691a3730b0b973e2340e38fce1b6ccb18d804e6aefe
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

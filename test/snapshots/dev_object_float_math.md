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
x64mac=8ee8049d0137e3981a107e91662aaa66c1276d0be143f259fbba4780b3e8c845
x64win=a3ba33210620110c1c25a4b395a9f1b63bc282bd0652d23f30d90017ce88f9df
x64mingw=a3ba33210620110c1c25a4b395a9f1b63bc282bd0652d23f30d90017ce88f9df
x64freebsd=255b4004c0c8fb4fe230ba476a12100192c4953547bf39563a966827dbc132a6
x64openbsd=aa98c73457bfe1489a42ef5d09ffb2e0e53b0b27cba30c1ee817156283f7177f
x64netbsd=20c759a61f0acf1c84b08d578ab098d5a300ac97fbfc28ae30632dc9a92ffcd2
x64musl=20c759a61f0acf1c84b08d578ab098d5a300ac97fbfc28ae30632dc9a92ffcd2
x64glibc=20c759a61f0acf1c84b08d578ab098d5a300ac97fbfc28ae30632dc9a92ffcd2
x64linux=20c759a61f0acf1c84b08d578ab098d5a300ac97fbfc28ae30632dc9a92ffcd2
x64elf=20c759a61f0acf1c84b08d578ab098d5a300ac97fbfc28ae30632dc9a92ffcd2
x64v1mac=8ee8049d0137e3981a107e91662aaa66c1276d0be143f259fbba4780b3e8c845
x64v1win=a3ba33210620110c1c25a4b395a9f1b63bc282bd0652d23f30d90017ce88f9df
x64v1mingw=a3ba33210620110c1c25a4b395a9f1b63bc282bd0652d23f30d90017ce88f9df
x64v1freebsd=255b4004c0c8fb4fe230ba476a12100192c4953547bf39563a966827dbc132a6
x64v1openbsd=aa98c73457bfe1489a42ef5d09ffb2e0e53b0b27cba30c1ee817156283f7177f
x64v1netbsd=20c759a61f0acf1c84b08d578ab098d5a300ac97fbfc28ae30632dc9a92ffcd2
x64v1musl=20c759a61f0acf1c84b08d578ab098d5a300ac97fbfc28ae30632dc9a92ffcd2
x64v1glibc=20c759a61f0acf1c84b08d578ab098d5a300ac97fbfc28ae30632dc9a92ffcd2
x64v1linux=20c759a61f0acf1c84b08d578ab098d5a300ac97fbfc28ae30632dc9a92ffcd2
x64v1elf=20c759a61f0acf1c84b08d578ab098d5a300ac97fbfc28ae30632dc9a92ffcd2
arm64mac=3e48d14df4f4bddef4d6e10eac6b05f130710be7dcb6c7f8aa6184fdf5afc8f1
arm64win=a241e7729536aa898142eb96ccb5635f9a3d18590ca4a636d35b10b8515bd194
arm64mingw=a241e7729536aa898142eb96ccb5635f9a3d18590ca4a636d35b10b8515bd194
arm64linux=d4d7a87440d8153595c3b4b9383eb2d7884965369b90afb53138eeb8425571c4
arm64musl=d4d7a87440d8153595c3b4b9383eb2d7884965369b90afb53138eeb8425571c4
arm64glibc=d4d7a87440d8153595c3b4b9383eb2d7884965369b90afb53138eeb8425571c4
arm64v1win=a241e7729536aa898142eb96ccb5635f9a3d18590ca4a636d35b10b8515bd194
arm64v1mingw=a241e7729536aa898142eb96ccb5635f9a3d18590ca4a636d35b10b8515bd194
arm64v1linux=d4d7a87440d8153595c3b4b9383eb2d7884965369b90afb53138eeb8425571c4
arm64v1musl=d4d7a87440d8153595c3b4b9383eb2d7884965369b90afb53138eeb8425571c4
arm64v1glibc=d4d7a87440d8153595c3b4b9383eb2d7884965369b90afb53138eeb8425571c4
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

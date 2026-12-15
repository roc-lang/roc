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
x64mac=603271ab9e2949fc882a356b45f60432abce616fb0e9508a1a4f35781abd5e9d
x64win=a3ba33210620110c1c25a4b395a9f1b63bc282bd0652d23f30d90017ce88f9df
x64mingw=a3ba33210620110c1c25a4b395a9f1b63bc282bd0652d23f30d90017ce88f9df
x64freebsd=df43beb271a3467de25bdda50ff31432bfc60dc77a0993af02f4e1f0938fcedf
x64openbsd=087e297b80509135ec01798a800512e128aa504887f2d068314d0f9b92d605a3
x64netbsd=868691b63c9a527c9f734918546868cef644a33f0ad42f596be844b5c66b0a1c
x64musl=868691b63c9a527c9f734918546868cef644a33f0ad42f596be844b5c66b0a1c
x64glibc=868691b63c9a527c9f734918546868cef644a33f0ad42f596be844b5c66b0a1c
x64linux=868691b63c9a527c9f734918546868cef644a33f0ad42f596be844b5c66b0a1c
x64elf=868691b63c9a527c9f734918546868cef644a33f0ad42f596be844b5c66b0a1c
x64v1mac=603271ab9e2949fc882a356b45f60432abce616fb0e9508a1a4f35781abd5e9d
x64v1win=a3ba33210620110c1c25a4b395a9f1b63bc282bd0652d23f30d90017ce88f9df
x64v1mingw=a3ba33210620110c1c25a4b395a9f1b63bc282bd0652d23f30d90017ce88f9df
x64v1freebsd=df43beb271a3467de25bdda50ff31432bfc60dc77a0993af02f4e1f0938fcedf
x64v1openbsd=087e297b80509135ec01798a800512e128aa504887f2d068314d0f9b92d605a3
x64v1netbsd=868691b63c9a527c9f734918546868cef644a33f0ad42f596be844b5c66b0a1c
x64v1musl=868691b63c9a527c9f734918546868cef644a33f0ad42f596be844b5c66b0a1c
x64v1glibc=868691b63c9a527c9f734918546868cef644a33f0ad42f596be844b5c66b0a1c
x64v1linux=868691b63c9a527c9f734918546868cef644a33f0ad42f596be844b5c66b0a1c
x64v1elf=868691b63c9a527c9f734918546868cef644a33f0ad42f596be844b5c66b0a1c
arm64mac=0e0d4c786993592fe2a0fd883259d346ba29558cdde2f698473aaa1532a3fcac
arm64win=a241e7729536aa898142eb96ccb5635f9a3d18590ca4a636d35b10b8515bd194
arm64mingw=a241e7729536aa898142eb96ccb5635f9a3d18590ca4a636d35b10b8515bd194
arm64linux=fa3a0b27ed2ad28b7c33e9032de1afcf2bc884133a2f5eccd59a34d98efc6e2c
arm64musl=fa3a0b27ed2ad28b7c33e9032de1afcf2bc884133a2f5eccd59a34d98efc6e2c
arm64glibc=fa3a0b27ed2ad28b7c33e9032de1afcf2bc884133a2f5eccd59a34d98efc6e2c
arm64v1win=a241e7729536aa898142eb96ccb5635f9a3d18590ca4a636d35b10b8515bd194
arm64v1mingw=a241e7729536aa898142eb96ccb5635f9a3d18590ca4a636d35b10b8515bd194
arm64v1linux=fa3a0b27ed2ad28b7c33e9032de1afcf2bc884133a2f5eccd59a34d98efc6e2c
arm64v1musl=fa3a0b27ed2ad28b7c33e9032de1afcf2bc884133a2f5eccd59a34d98efc6e2c
arm64v1glibc=fa3a0b27ed2ad28b7c33e9032de1afcf2bc884133a2f5eccd59a34d98efc6e2c
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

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
x64mac=374b8e576736539723c6bae851477b6949a2a58039110840d5cc68affb8e175f
x64win=d4acbc3929bd96800cd6a305c530e5aa23e275fb5253dc7c1bb21ae06df481c7
x64mingw=d4acbc3929bd96800cd6a305c530e5aa23e275fb5253dc7c1bb21ae06df481c7
x64freebsd=755f4e9cc5eaaceb33830f92dd116a9d036719b12ff9dc2e0ed8e211e8cf3b55
x64openbsd=525bcf6e9fa87b7a426c3efe6e913c0b0542ac36721f50464d4ba722145b7f10
x64netbsd=b05662adbfccc67f0e5c255b3778e704861d126d91629f529729324a96a9b05a
x64musl=b05662adbfccc67f0e5c255b3778e704861d126d91629f529729324a96a9b05a
x64glibc=b05662adbfccc67f0e5c255b3778e704861d126d91629f529729324a96a9b05a
x64linux=b05662adbfccc67f0e5c255b3778e704861d126d91629f529729324a96a9b05a
x64elf=b05662adbfccc67f0e5c255b3778e704861d126d91629f529729324a96a9b05a
x64v1mac=374b8e576736539723c6bae851477b6949a2a58039110840d5cc68affb8e175f
x64v1win=d4acbc3929bd96800cd6a305c530e5aa23e275fb5253dc7c1bb21ae06df481c7
x64v1mingw=d4acbc3929bd96800cd6a305c530e5aa23e275fb5253dc7c1bb21ae06df481c7
x64v1freebsd=755f4e9cc5eaaceb33830f92dd116a9d036719b12ff9dc2e0ed8e211e8cf3b55
x64v1openbsd=525bcf6e9fa87b7a426c3efe6e913c0b0542ac36721f50464d4ba722145b7f10
x64v1netbsd=b05662adbfccc67f0e5c255b3778e704861d126d91629f529729324a96a9b05a
x64v1musl=b05662adbfccc67f0e5c255b3778e704861d126d91629f529729324a96a9b05a
x64v1glibc=b05662adbfccc67f0e5c255b3778e704861d126d91629f529729324a96a9b05a
x64v1linux=b05662adbfccc67f0e5c255b3778e704861d126d91629f529729324a96a9b05a
x64v1elf=b05662adbfccc67f0e5c255b3778e704861d126d91629f529729324a96a9b05a
arm64mac=31e50493c221e17deea0bc09a678b6820b00f269e5f0d40e7f0bd25b1f99322c
arm64win=15f5d5378d67f7a3c9bc5012fa5149d8965c9f4aae7603126961e209c7edfb85
arm64mingw=15f5d5378d67f7a3c9bc5012fa5149d8965c9f4aae7603126961e209c7edfb85
arm64linux=30fe3eeab47df0cb98564bee47b97b5e630d3f10744cc41fe2a1dcfd9fadd253
arm64musl=30fe3eeab47df0cb98564bee47b97b5e630d3f10744cc41fe2a1dcfd9fadd253
arm64glibc=30fe3eeab47df0cb98564bee47b97b5e630d3f10744cc41fe2a1dcfd9fadd253
arm64v1win=15f5d5378d67f7a3c9bc5012fa5149d8965c9f4aae7603126961e209c7edfb85
arm64v1mingw=15f5d5378d67f7a3c9bc5012fa5149d8965c9f4aae7603126961e209c7edfb85
arm64v1linux=30fe3eeab47df0cb98564bee47b97b5e630d3f10744cc41fe2a1dcfd9fadd253
arm64v1musl=30fe3eeab47df0cb98564bee47b97b5e630d3f10744cc41fe2a1dcfd9fadd253
arm64v1glibc=30fe3eeab47df0cb98564bee47b97b5e630d3f10744cc41fe2a1dcfd9fadd253
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

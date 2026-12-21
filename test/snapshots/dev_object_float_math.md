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
x64mac=e08c3dbe05c3093fc80fe874f7b13efc1226c65bdfe27db093cc78b86238a1ea
x64win=7c15fd9dcc8258f51aedb33e95fed07e5a36a45a5d4adb15d8ed354f79d3148c
x64mingw=7c15fd9dcc8258f51aedb33e95fed07e5a36a45a5d4adb15d8ed354f79d3148c
x64freebsd=2b98fd5bc5421c465d2c7328d2cb6c4c7d42483513cd5cdffe517c7b748a1bbf
x64openbsd=cadbf80df182b368b19466d416ac0a901176f6b0ee3f6fc3da2dca7b40bd1f59
x64netbsd=85eb7394d9c96ba6e06fdfbb4b5781294208cfc9329b9e909af790c8ef1bcaca
x64musl=85eb7394d9c96ba6e06fdfbb4b5781294208cfc9329b9e909af790c8ef1bcaca
x64glibc=85eb7394d9c96ba6e06fdfbb4b5781294208cfc9329b9e909af790c8ef1bcaca
x64linux=85eb7394d9c96ba6e06fdfbb4b5781294208cfc9329b9e909af790c8ef1bcaca
x64elf=85eb7394d9c96ba6e06fdfbb4b5781294208cfc9329b9e909af790c8ef1bcaca
x64v1mac=e08c3dbe05c3093fc80fe874f7b13efc1226c65bdfe27db093cc78b86238a1ea
x64v1win=7c15fd9dcc8258f51aedb33e95fed07e5a36a45a5d4adb15d8ed354f79d3148c
x64v1mingw=7c15fd9dcc8258f51aedb33e95fed07e5a36a45a5d4adb15d8ed354f79d3148c
x64v1freebsd=2b98fd5bc5421c465d2c7328d2cb6c4c7d42483513cd5cdffe517c7b748a1bbf
x64v1openbsd=cadbf80df182b368b19466d416ac0a901176f6b0ee3f6fc3da2dca7b40bd1f59
x64v1netbsd=85eb7394d9c96ba6e06fdfbb4b5781294208cfc9329b9e909af790c8ef1bcaca
x64v1musl=85eb7394d9c96ba6e06fdfbb4b5781294208cfc9329b9e909af790c8ef1bcaca
x64v1glibc=85eb7394d9c96ba6e06fdfbb4b5781294208cfc9329b9e909af790c8ef1bcaca
x64v1linux=85eb7394d9c96ba6e06fdfbb4b5781294208cfc9329b9e909af790c8ef1bcaca
x64v1elf=85eb7394d9c96ba6e06fdfbb4b5781294208cfc9329b9e909af790c8ef1bcaca
arm64mac=3edc108ff0cb4dfab1d40ad114f0dd5787ad3e5efe9346472b90d59e08b61c09
arm64win=f1d8928aee1dd92a35070f566d07bce76194f5705908da7416bba68fe4b7bbe9
arm64mingw=f1d8928aee1dd92a35070f566d07bce76194f5705908da7416bba68fe4b7bbe9
arm64linux=5a43a6539c2692c3740b3fedcb20a94d1c6f3d87127aee4e1bfd1e773f6aca0b
arm64musl=5a43a6539c2692c3740b3fedcb20a94d1c6f3d87127aee4e1bfd1e773f6aca0b
arm64glibc=5a43a6539c2692c3740b3fedcb20a94d1c6f3d87127aee4e1bfd1e773f6aca0b
arm64v1win=f1d8928aee1dd92a35070f566d07bce76194f5705908da7416bba68fe4b7bbe9
arm64v1mingw=f1d8928aee1dd92a35070f566d07bce76194f5705908da7416bba68fe4b7bbe9
arm64v1linux=5a43a6539c2692c3740b3fedcb20a94d1c6f3d87127aee4e1bfd1e773f6aca0b
arm64v1musl=5a43a6539c2692c3740b3fedcb20a94d1c6f3d87127aee4e1bfd1e773f6aca0b
arm64v1glibc=5a43a6539c2692c3740b3fedcb20a94d1c6f3d87127aee4e1bfd1e773f6aca0b
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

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
x64mac=c50dfd6085bb1b16492b845b5fdd6767c021be32342e55afcd3ff9e2287276ad
x64win=ccc59189b7f08dd79caa00257d3e2c4cf4a1862afe63bb5e2cb774f2e8e6035b
x64mingw=ccc59189b7f08dd79caa00257d3e2c4cf4a1862afe63bb5e2cb774f2e8e6035b
x64freebsd=318a6ed4a7b42c838d7290c121f95c593ef5dcad981ee509244368e750e2344f
x64openbsd=0a98383eb0a9ba571bc1cb482e8fe6206647173d8c77d60c32cf3c1feb5398e1
x64netbsd=16e1b5d0b9cdfa9ccc72871d36507431aafcaf91146fa755910221706a5f76de
x64musl=16e1b5d0b9cdfa9ccc72871d36507431aafcaf91146fa755910221706a5f76de
x64glibc=16e1b5d0b9cdfa9ccc72871d36507431aafcaf91146fa755910221706a5f76de
x64linux=16e1b5d0b9cdfa9ccc72871d36507431aafcaf91146fa755910221706a5f76de
x64elf=16e1b5d0b9cdfa9ccc72871d36507431aafcaf91146fa755910221706a5f76de
x64v1mac=c50dfd6085bb1b16492b845b5fdd6767c021be32342e55afcd3ff9e2287276ad
x64v1win=ccc59189b7f08dd79caa00257d3e2c4cf4a1862afe63bb5e2cb774f2e8e6035b
x64v1mingw=ccc59189b7f08dd79caa00257d3e2c4cf4a1862afe63bb5e2cb774f2e8e6035b
x64v1freebsd=318a6ed4a7b42c838d7290c121f95c593ef5dcad981ee509244368e750e2344f
x64v1openbsd=0a98383eb0a9ba571bc1cb482e8fe6206647173d8c77d60c32cf3c1feb5398e1
x64v1netbsd=16e1b5d0b9cdfa9ccc72871d36507431aafcaf91146fa755910221706a5f76de
x64v1musl=16e1b5d0b9cdfa9ccc72871d36507431aafcaf91146fa755910221706a5f76de
x64v1glibc=16e1b5d0b9cdfa9ccc72871d36507431aafcaf91146fa755910221706a5f76de
x64v1linux=16e1b5d0b9cdfa9ccc72871d36507431aafcaf91146fa755910221706a5f76de
x64v1elf=16e1b5d0b9cdfa9ccc72871d36507431aafcaf91146fa755910221706a5f76de
arm64mac=3b157a564d7b91470d594fdb8ab3faf504a997020cda867cb70c3a1f897c7525
arm64win=305cff9688c2e12617794e58e022e22629c6c8976e08b29f37abf87612464d80
arm64mingw=305cff9688c2e12617794e58e022e22629c6c8976e08b29f37abf87612464d80
arm64linux=6dae0855dfe018e62eb09f35a8461caaa1bfac0d9e51a66864f2eb98a2ef2de2
arm64musl=6dae0855dfe018e62eb09f35a8461caaa1bfac0d9e51a66864f2eb98a2ef2de2
arm64glibc=6dae0855dfe018e62eb09f35a8461caaa1bfac0d9e51a66864f2eb98a2ef2de2
arm64v1win=305cff9688c2e12617794e58e022e22629c6c8976e08b29f37abf87612464d80
arm64v1mingw=305cff9688c2e12617794e58e022e22629c6c8976e08b29f37abf87612464d80
arm64v1linux=6dae0855dfe018e62eb09f35a8461caaa1bfac0d9e51a66864f2eb98a2ef2de2
arm64v1musl=6dae0855dfe018e62eb09f35a8461caaa1bfac0d9e51a66864f2eb98a2ef2de2
arm64v1glibc=6dae0855dfe018e62eb09f35a8461caaa1bfac0d9e51a66864f2eb98a2ef2de2
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

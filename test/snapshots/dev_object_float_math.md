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
x64mac=1398c956bdae601d7e3eb3efebe8c1280a35e2b6c6a5d506d3f491d4bfe34bdf
x64win=8f98950ae500a1fa9bba63f8f89f79a2b2e00008e004b31a6b58e99ee0f5fb11
x64mingw=8f98950ae500a1fa9bba63f8f89f79a2b2e00008e004b31a6b58e99ee0f5fb11
x64freebsd=f528b2c6e8abaa1e562ffbfd36fa62b21042b2a9489111819490772e2c71ebc2
x64openbsd=28b6ca1f569db73adcf53a134f2f6a1673921b16176fb7e94f7f1d9cfe224a00
x64netbsd=ef7010307ce1e8f414249336128697880b365433ed6d527841710c748ce8d2da
x64musl=ef7010307ce1e8f414249336128697880b365433ed6d527841710c748ce8d2da
x64glibc=ef7010307ce1e8f414249336128697880b365433ed6d527841710c748ce8d2da
x64linux=ef7010307ce1e8f414249336128697880b365433ed6d527841710c748ce8d2da
x64elf=ef7010307ce1e8f414249336128697880b365433ed6d527841710c748ce8d2da
x64v1mac=1398c956bdae601d7e3eb3efebe8c1280a35e2b6c6a5d506d3f491d4bfe34bdf
x64v1win=8f98950ae500a1fa9bba63f8f89f79a2b2e00008e004b31a6b58e99ee0f5fb11
x64v1mingw=8f98950ae500a1fa9bba63f8f89f79a2b2e00008e004b31a6b58e99ee0f5fb11
x64v1freebsd=f528b2c6e8abaa1e562ffbfd36fa62b21042b2a9489111819490772e2c71ebc2
x64v1openbsd=28b6ca1f569db73adcf53a134f2f6a1673921b16176fb7e94f7f1d9cfe224a00
x64v1netbsd=ef7010307ce1e8f414249336128697880b365433ed6d527841710c748ce8d2da
x64v1musl=ef7010307ce1e8f414249336128697880b365433ed6d527841710c748ce8d2da
x64v1glibc=ef7010307ce1e8f414249336128697880b365433ed6d527841710c748ce8d2da
x64v1linux=ef7010307ce1e8f414249336128697880b365433ed6d527841710c748ce8d2da
x64v1elf=ef7010307ce1e8f414249336128697880b365433ed6d527841710c748ce8d2da
arm64mac=5bb7be3f9e72a89b2109ab785eeac51b6397f755f2adf8313a7c94e7c12d3d4f
arm64win=5c03c2eea79fe399275bdb18a386964efbc7aeb9d8702ba8137ecfd256e09b34
arm64mingw=5c03c2eea79fe399275bdb18a386964efbc7aeb9d8702ba8137ecfd256e09b34
arm64linux=78d54f63386bf3dc8dd211bb74f7e7348be46d4c56918500da59dc48aec8e028
arm64musl=78d54f63386bf3dc8dd211bb74f7e7348be46d4c56918500da59dc48aec8e028
arm64glibc=78d54f63386bf3dc8dd211bb74f7e7348be46d4c56918500da59dc48aec8e028
arm64v1win=5c03c2eea79fe399275bdb18a386964efbc7aeb9d8702ba8137ecfd256e09b34
arm64v1mingw=5c03c2eea79fe399275bdb18a386964efbc7aeb9d8702ba8137ecfd256e09b34
arm64v1linux=78d54f63386bf3dc8dd211bb74f7e7348be46d4c56918500da59dc48aec8e028
arm64v1musl=78d54f63386bf3dc8dd211bb74f7e7348be46d4c56918500da59dc48aec8e028
arm64v1glibc=78d54f63386bf3dc8dd211bb74f7e7348be46d4c56918500da59dc48aec8e028
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

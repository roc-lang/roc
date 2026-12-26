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
x64mac=49165b2efc321559017d3559147e2587564779e2c4d9a4c62b93db3affd5a321
x64win=f929937bea8e2a1098f068b704c859b2bb8bdc00fcf1a95726652b430e914849
x64mingw=f929937bea8e2a1098f068b704c859b2bb8bdc00fcf1a95726652b430e914849
x64freebsd=78d0c05681bfa5660baa4f19318560db2b27e372d831b310beaef1e16c1f9887
x64openbsd=c56e98304e3cb9d0ddc36bb07ee0346adb3cf3d3388a3a57ade577d3ba8c8bd1
x64netbsd=e65f990dd493eb0a225b0db13e5353b959f1a90aa2e8f811288aa8ebf4552458
x64musl=e65f990dd493eb0a225b0db13e5353b959f1a90aa2e8f811288aa8ebf4552458
x64glibc=e65f990dd493eb0a225b0db13e5353b959f1a90aa2e8f811288aa8ebf4552458
x64linux=e65f990dd493eb0a225b0db13e5353b959f1a90aa2e8f811288aa8ebf4552458
x64elf=e65f990dd493eb0a225b0db13e5353b959f1a90aa2e8f811288aa8ebf4552458
x64v1mac=49165b2efc321559017d3559147e2587564779e2c4d9a4c62b93db3affd5a321
x64v1win=f929937bea8e2a1098f068b704c859b2bb8bdc00fcf1a95726652b430e914849
x64v1mingw=f929937bea8e2a1098f068b704c859b2bb8bdc00fcf1a95726652b430e914849
x64v1freebsd=78d0c05681bfa5660baa4f19318560db2b27e372d831b310beaef1e16c1f9887
x64v1openbsd=c56e98304e3cb9d0ddc36bb07ee0346adb3cf3d3388a3a57ade577d3ba8c8bd1
x64v1netbsd=e65f990dd493eb0a225b0db13e5353b959f1a90aa2e8f811288aa8ebf4552458
x64v1musl=e65f990dd493eb0a225b0db13e5353b959f1a90aa2e8f811288aa8ebf4552458
x64v1glibc=e65f990dd493eb0a225b0db13e5353b959f1a90aa2e8f811288aa8ebf4552458
x64v1linux=e65f990dd493eb0a225b0db13e5353b959f1a90aa2e8f811288aa8ebf4552458
x64v1elf=e65f990dd493eb0a225b0db13e5353b959f1a90aa2e8f811288aa8ebf4552458
arm64mac=7d3bf62ce42d824a4c22637acf2c697a1ff497b88e5087724b2d260062e4771d
arm64win=b2b505e5eb4db48df65bc722f388370a8db3275be5fb69cb5d4153d5f9c05acb
arm64mingw=b2b505e5eb4db48df65bc722f388370a8db3275be5fb69cb5d4153d5f9c05acb
arm64linux=1f522b9b9b38cf628c8a773a8d4ad900c6a78b1b09470191ff697356b8eb8b1e
arm64musl=1f522b9b9b38cf628c8a773a8d4ad900c6a78b1b09470191ff697356b8eb8b1e
arm64glibc=1f522b9b9b38cf628c8a773a8d4ad900c6a78b1b09470191ff697356b8eb8b1e
arm64v1win=b2b505e5eb4db48df65bc722f388370a8db3275be5fb69cb5d4153d5f9c05acb
arm64v1mingw=b2b505e5eb4db48df65bc722f388370a8db3275be5fb69cb5d4153d5f9c05acb
arm64v1linux=1f522b9b9b38cf628c8a773a8d4ad900c6a78b1b09470191ff697356b8eb8b1e
arm64v1musl=1f522b9b9b38cf628c8a773a8d4ad900c6a78b1b09470191ff697356b8eb8b1e
arm64v1glibc=1f522b9b9b38cf628c8a773a8d4ad900c6a78b1b09470191ff697356b8eb8b1e
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

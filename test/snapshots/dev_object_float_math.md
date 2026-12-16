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
x64mac=4a9ad3772c571f29a676ec20a89161aea59d5aa40fb6a44232c72753294111bb
x64win=946598bd78bc6a24fe38799a42e33ac05830b36f6a2f214621ef5581f758a806
x64mingw=946598bd78bc6a24fe38799a42e33ac05830b36f6a2f214621ef5581f758a806
x64freebsd=2788e2e75c3d2a57c770a3d0e00091fad663fb11b49c0a56597639d5fea483a5
x64openbsd=5f1b64103f6336fb48f00abfff974b806e37f4fe499a4d88bf73ae40c7d54ad8
x64netbsd=1be2273502eec7af756d6563095abed051b5fbbde4d2348e7a586abdbb33fca9
x64musl=1be2273502eec7af756d6563095abed051b5fbbde4d2348e7a586abdbb33fca9
x64glibc=1be2273502eec7af756d6563095abed051b5fbbde4d2348e7a586abdbb33fca9
x64linux=1be2273502eec7af756d6563095abed051b5fbbde4d2348e7a586abdbb33fca9
x64elf=1be2273502eec7af756d6563095abed051b5fbbde4d2348e7a586abdbb33fca9
x64v1mac=4a9ad3772c571f29a676ec20a89161aea59d5aa40fb6a44232c72753294111bb
x64v1win=946598bd78bc6a24fe38799a42e33ac05830b36f6a2f214621ef5581f758a806
x64v1mingw=946598bd78bc6a24fe38799a42e33ac05830b36f6a2f214621ef5581f758a806
x64v1freebsd=2788e2e75c3d2a57c770a3d0e00091fad663fb11b49c0a56597639d5fea483a5
x64v1openbsd=5f1b64103f6336fb48f00abfff974b806e37f4fe499a4d88bf73ae40c7d54ad8
x64v1netbsd=1be2273502eec7af756d6563095abed051b5fbbde4d2348e7a586abdbb33fca9
x64v1musl=1be2273502eec7af756d6563095abed051b5fbbde4d2348e7a586abdbb33fca9
x64v1glibc=1be2273502eec7af756d6563095abed051b5fbbde4d2348e7a586abdbb33fca9
x64v1linux=1be2273502eec7af756d6563095abed051b5fbbde4d2348e7a586abdbb33fca9
x64v1elf=1be2273502eec7af756d6563095abed051b5fbbde4d2348e7a586abdbb33fca9
arm64mac=98f6c8e2529fffa0aa3194df0e0de352b6ac421753c3afa313335dccc65fbbe9
arm64win=c82cbfbe63c985749e94b5f6a62674ccef517e432a6db661342797cdcdffd19b
arm64mingw=c82cbfbe63c985749e94b5f6a62674ccef517e432a6db661342797cdcdffd19b
arm64linux=f28fa40af2e77f0b632e4dc1819ed23ae6d3f978d9a3608406293cf27cf5511c
arm64musl=f28fa40af2e77f0b632e4dc1819ed23ae6d3f978d9a3608406293cf27cf5511c
arm64glibc=f28fa40af2e77f0b632e4dc1819ed23ae6d3f978d9a3608406293cf27cf5511c
arm64v1win=c82cbfbe63c985749e94b5f6a62674ccef517e432a6db661342797cdcdffd19b
arm64v1mingw=c82cbfbe63c985749e94b5f6a62674ccef517e432a6db661342797cdcdffd19b
arm64v1linux=f28fa40af2e77f0b632e4dc1819ed23ae6d3f978d9a3608406293cf27cf5511c
arm64v1musl=f28fa40af2e77f0b632e4dc1819ed23ae6d3f978d9a3608406293cf27cf5511c
arm64v1glibc=f28fa40af2e77f0b632e4dc1819ed23ae6d3f978d9a3608406293cf27cf5511c
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

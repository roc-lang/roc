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
x64mac=4578fa69fde67c4965cae256ddc755b25a79539f94d100dc42722a3025441c20
x64win=efb453bef6e1aa25c9c2f2c6c25cd3a00ef16b2cc3f7658f3839fbd87b13bf4c
x64mingw=efb453bef6e1aa25c9c2f2c6c25cd3a00ef16b2cc3f7658f3839fbd87b13bf4c
x64freebsd=53af8f2201aa1d06d310f42e5fda3a7a02b0361a4a16a9737d273fe535df2abe
x64openbsd=0f0d88f16217fb8a694acff0b90df4c07989902e2a1f686a96d1569bc5c4d73d
x64netbsd=bb7381029135dfdefa90a0ca70182229773e67f22326b0a455dafae7b1670aca
x64musl=bb7381029135dfdefa90a0ca70182229773e67f22326b0a455dafae7b1670aca
x64glibc=bb7381029135dfdefa90a0ca70182229773e67f22326b0a455dafae7b1670aca
x64linux=bb7381029135dfdefa90a0ca70182229773e67f22326b0a455dafae7b1670aca
x64elf=bb7381029135dfdefa90a0ca70182229773e67f22326b0a455dafae7b1670aca
x64v1mac=4578fa69fde67c4965cae256ddc755b25a79539f94d100dc42722a3025441c20
x64v1win=efb453bef6e1aa25c9c2f2c6c25cd3a00ef16b2cc3f7658f3839fbd87b13bf4c
x64v1mingw=efb453bef6e1aa25c9c2f2c6c25cd3a00ef16b2cc3f7658f3839fbd87b13bf4c
x64v1freebsd=53af8f2201aa1d06d310f42e5fda3a7a02b0361a4a16a9737d273fe535df2abe
x64v1openbsd=0f0d88f16217fb8a694acff0b90df4c07989902e2a1f686a96d1569bc5c4d73d
x64v1netbsd=bb7381029135dfdefa90a0ca70182229773e67f22326b0a455dafae7b1670aca
x64v1musl=bb7381029135dfdefa90a0ca70182229773e67f22326b0a455dafae7b1670aca
x64v1glibc=bb7381029135dfdefa90a0ca70182229773e67f22326b0a455dafae7b1670aca
x64v1linux=bb7381029135dfdefa90a0ca70182229773e67f22326b0a455dafae7b1670aca
x64v1elf=bb7381029135dfdefa90a0ca70182229773e67f22326b0a455dafae7b1670aca
arm64mac=777c51297e5d786b71017124646ef19244581680bd0b06c1cb59c8102b0a8215
arm64win=335d82a7ceb9dbcbf56ebb518495c54c8bd8888b6d435a427a7dc7c6b67b0ebb
arm64mingw=335d82a7ceb9dbcbf56ebb518495c54c8bd8888b6d435a427a7dc7c6b67b0ebb
arm64linux=dddb724dbdbb0a5702b6d37713e355037eb0b0a7ae7678efbca698b85a93f340
arm64musl=dddb724dbdbb0a5702b6d37713e355037eb0b0a7ae7678efbca698b85a93f340
arm64glibc=dddb724dbdbb0a5702b6d37713e355037eb0b0a7ae7678efbca698b85a93f340
arm64v1win=335d82a7ceb9dbcbf56ebb518495c54c8bd8888b6d435a427a7dc7c6b67b0ebb
arm64v1mingw=335d82a7ceb9dbcbf56ebb518495c54c8bd8888b6d435a427a7dc7c6b67b0ebb
arm64v1linux=dddb724dbdbb0a5702b6d37713e355037eb0b0a7ae7678efbca698b85a93f340
arm64v1musl=dddb724dbdbb0a5702b6d37713e355037eb0b0a7ae7678efbca698b85a93f340
arm64v1glibc=dddb724dbdbb0a5702b6d37713e355037eb0b0a7ae7678efbca698b85a93f340
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

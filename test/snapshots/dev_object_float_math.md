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
x64mac=0c54693143732b4ddb27ea8c6a3c7401867baa4b28c86bb7031e2edf1ff8ee0d
x64win=b5cf6ca0ed22451b9601cdac6fccb9ba6df3f3cd0611f9149c383140ee6121e4
x64mingw=b5cf6ca0ed22451b9601cdac6fccb9ba6df3f3cd0611f9149c383140ee6121e4
x64freebsd=b431804ab1a568da1d8f45e9cae1d51a81a018be6275d68eb331dbcdce5da199
x64openbsd=48d9d91dd8c7c57fa58fbe4d1b909d0a25768312aa7ca6497587beeb021e9fae
x64netbsd=724d7e69d0a1412cea011b1c1560a07bb6034dcf2bb65e8a16e0e921cf8b4f62
x64musl=724d7e69d0a1412cea011b1c1560a07bb6034dcf2bb65e8a16e0e921cf8b4f62
x64glibc=724d7e69d0a1412cea011b1c1560a07bb6034dcf2bb65e8a16e0e921cf8b4f62
x64linux=724d7e69d0a1412cea011b1c1560a07bb6034dcf2bb65e8a16e0e921cf8b4f62
x64elf=724d7e69d0a1412cea011b1c1560a07bb6034dcf2bb65e8a16e0e921cf8b4f62
x64v1mac=0c54693143732b4ddb27ea8c6a3c7401867baa4b28c86bb7031e2edf1ff8ee0d
x64v1win=b5cf6ca0ed22451b9601cdac6fccb9ba6df3f3cd0611f9149c383140ee6121e4
x64v1mingw=b5cf6ca0ed22451b9601cdac6fccb9ba6df3f3cd0611f9149c383140ee6121e4
x64v1freebsd=b431804ab1a568da1d8f45e9cae1d51a81a018be6275d68eb331dbcdce5da199
x64v1openbsd=48d9d91dd8c7c57fa58fbe4d1b909d0a25768312aa7ca6497587beeb021e9fae
x64v1netbsd=724d7e69d0a1412cea011b1c1560a07bb6034dcf2bb65e8a16e0e921cf8b4f62
x64v1musl=724d7e69d0a1412cea011b1c1560a07bb6034dcf2bb65e8a16e0e921cf8b4f62
x64v1glibc=724d7e69d0a1412cea011b1c1560a07bb6034dcf2bb65e8a16e0e921cf8b4f62
x64v1linux=724d7e69d0a1412cea011b1c1560a07bb6034dcf2bb65e8a16e0e921cf8b4f62
x64v1elf=724d7e69d0a1412cea011b1c1560a07bb6034dcf2bb65e8a16e0e921cf8b4f62
arm64mac=30c1c76d290a14f22f06b1b20f7ab9d33f0f67200ccbcf38dbde76db5164a405
arm64win=c14f8c7084a1b63565124f8604a993e01eba688cf9556e88b2d78b7e1cfc579b
arm64mingw=c14f8c7084a1b63565124f8604a993e01eba688cf9556e88b2d78b7e1cfc579b
arm64linux=ecadadddf3e3eed23b22fd49364c9e72422e4025b8e32f5ab84614c2e138502c
arm64musl=ecadadddf3e3eed23b22fd49364c9e72422e4025b8e32f5ab84614c2e138502c
arm64glibc=ecadadddf3e3eed23b22fd49364c9e72422e4025b8e32f5ab84614c2e138502c
arm64v1win=c14f8c7084a1b63565124f8604a993e01eba688cf9556e88b2d78b7e1cfc579b
arm64v1mingw=c14f8c7084a1b63565124f8604a993e01eba688cf9556e88b2d78b7e1cfc579b
arm64v1linux=ecadadddf3e3eed23b22fd49364c9e72422e4025b8e32f5ab84614c2e138502c
arm64v1musl=ecadadddf3e3eed23b22fd49364c9e72422e4025b8e32f5ab84614c2e138502c
arm64v1glibc=ecadadddf3e3eed23b22fd49364c9e72422e4025b8e32f5ab84614c2e138502c
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

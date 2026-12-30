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
x64mac=c206ee7d08a723a40bf430191bb5e9c3035f7228696600057ef9b987e1d27696
x64win=fecbbb8d5cd273f58dd45d372ed70a1940ac0b26a61ba0a0c34d1d760c67f781
x64mingw=fecbbb8d5cd273f58dd45d372ed70a1940ac0b26a61ba0a0c34d1d760c67f781
x64freebsd=2c9084106777d767c8c8eef3457499072f17ce88645a8660103819e033fffcaf
x64openbsd=526a4dfe53ca5b98ffe191526702319e3cc02bc71da1980d93053a46a2b8b034
x64netbsd=28bf2ec1cfa1d862b1ecbd0358b6f7ed887eb1939a57cc8a7f2ef7b1ffd1e5a1
x64musl=28bf2ec1cfa1d862b1ecbd0358b6f7ed887eb1939a57cc8a7f2ef7b1ffd1e5a1
x64glibc=28bf2ec1cfa1d862b1ecbd0358b6f7ed887eb1939a57cc8a7f2ef7b1ffd1e5a1
x64linux=28bf2ec1cfa1d862b1ecbd0358b6f7ed887eb1939a57cc8a7f2ef7b1ffd1e5a1
x64elf=28bf2ec1cfa1d862b1ecbd0358b6f7ed887eb1939a57cc8a7f2ef7b1ffd1e5a1
x64v1mac=c206ee7d08a723a40bf430191bb5e9c3035f7228696600057ef9b987e1d27696
x64v1win=fecbbb8d5cd273f58dd45d372ed70a1940ac0b26a61ba0a0c34d1d760c67f781
x64v1mingw=fecbbb8d5cd273f58dd45d372ed70a1940ac0b26a61ba0a0c34d1d760c67f781
x64v1freebsd=2c9084106777d767c8c8eef3457499072f17ce88645a8660103819e033fffcaf
x64v1openbsd=526a4dfe53ca5b98ffe191526702319e3cc02bc71da1980d93053a46a2b8b034
x64v1netbsd=28bf2ec1cfa1d862b1ecbd0358b6f7ed887eb1939a57cc8a7f2ef7b1ffd1e5a1
x64v1musl=28bf2ec1cfa1d862b1ecbd0358b6f7ed887eb1939a57cc8a7f2ef7b1ffd1e5a1
x64v1glibc=28bf2ec1cfa1d862b1ecbd0358b6f7ed887eb1939a57cc8a7f2ef7b1ffd1e5a1
x64v1linux=28bf2ec1cfa1d862b1ecbd0358b6f7ed887eb1939a57cc8a7f2ef7b1ffd1e5a1
x64v1elf=28bf2ec1cfa1d862b1ecbd0358b6f7ed887eb1939a57cc8a7f2ef7b1ffd1e5a1
arm64mac=c5a6cbd9e8b69a083df00cd564e05deb36d05d0c70c3adaed8928a171f6a4572
arm64win=9ffed53127049234713245f208cb7478806abcc3ff7810a665faae2d1242cea1
arm64mingw=9ffed53127049234713245f208cb7478806abcc3ff7810a665faae2d1242cea1
arm64linux=9da47eba8514eafd2577f7fb7cb531b9ae6f546320fc6f36a9e62cd48d468a61
arm64musl=9da47eba8514eafd2577f7fb7cb531b9ae6f546320fc6f36a9e62cd48d468a61
arm64glibc=9da47eba8514eafd2577f7fb7cb531b9ae6f546320fc6f36a9e62cd48d468a61
arm64v1win=9ffed53127049234713245f208cb7478806abcc3ff7810a665faae2d1242cea1
arm64v1mingw=9ffed53127049234713245f208cb7478806abcc3ff7810a665faae2d1242cea1
arm64v1linux=9da47eba8514eafd2577f7fb7cb531b9ae6f546320fc6f36a9e62cd48d468a61
arm64v1musl=9da47eba8514eafd2577f7fb7cb531b9ae6f546320fc6f36a9e62cd48d468a61
arm64v1glibc=9da47eba8514eafd2577f7fb7cb531b9ae6f546320fc6f36a9e62cd48d468a61
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

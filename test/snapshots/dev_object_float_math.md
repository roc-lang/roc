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
x64mac=30b184fecb94c14ec07b598ba46a0d3e3a289e27de6909e462599ef5fdf15c44
x64win=5d732d9d449841ae47f21085c00cf0084d4963f323b29db4711aa8768b944010
x64mingw=5d732d9d449841ae47f21085c00cf0084d4963f323b29db4711aa8768b944010
x64freebsd=15aec99aad08f6c9fcfe8e10af3864885b1b5ebd6e19a2584ce50e94479e8abe
x64openbsd=4413dbc85006631e973941c66d7323781ee1f507c29e89cd9f1a52b841dad904
x64netbsd=0b40dbb54acf20d6003cd8c6cf9ed1bd18d7ccd2d540cd85c26524abfbd6758d
x64musl=0b40dbb54acf20d6003cd8c6cf9ed1bd18d7ccd2d540cd85c26524abfbd6758d
x64glibc=0b40dbb54acf20d6003cd8c6cf9ed1bd18d7ccd2d540cd85c26524abfbd6758d
x64linux=0b40dbb54acf20d6003cd8c6cf9ed1bd18d7ccd2d540cd85c26524abfbd6758d
x64elf=0b40dbb54acf20d6003cd8c6cf9ed1bd18d7ccd2d540cd85c26524abfbd6758d
x64v1mac=30b184fecb94c14ec07b598ba46a0d3e3a289e27de6909e462599ef5fdf15c44
x64v1win=5d732d9d449841ae47f21085c00cf0084d4963f323b29db4711aa8768b944010
x64v1mingw=5d732d9d449841ae47f21085c00cf0084d4963f323b29db4711aa8768b944010
x64v1freebsd=15aec99aad08f6c9fcfe8e10af3864885b1b5ebd6e19a2584ce50e94479e8abe
x64v1openbsd=4413dbc85006631e973941c66d7323781ee1f507c29e89cd9f1a52b841dad904
x64v1netbsd=0b40dbb54acf20d6003cd8c6cf9ed1bd18d7ccd2d540cd85c26524abfbd6758d
x64v1musl=0b40dbb54acf20d6003cd8c6cf9ed1bd18d7ccd2d540cd85c26524abfbd6758d
x64v1glibc=0b40dbb54acf20d6003cd8c6cf9ed1bd18d7ccd2d540cd85c26524abfbd6758d
x64v1linux=0b40dbb54acf20d6003cd8c6cf9ed1bd18d7ccd2d540cd85c26524abfbd6758d
x64v1elf=0b40dbb54acf20d6003cd8c6cf9ed1bd18d7ccd2d540cd85c26524abfbd6758d
arm64mac=4c883d780294fca67b94b500e69d2ff4c26743c7a2c8e9f43fe7a4893f49f936
arm64win=0816757e391f2eaf9a7bfcc293d0af0112047b661e7eb96716bd2cb8a997e330
arm64mingw=0816757e391f2eaf9a7bfcc293d0af0112047b661e7eb96716bd2cb8a997e330
arm64linux=55a0b047808bbea79b8f8339f5eb5d27be35f8b641547309da0a52d83f3b255e
arm64musl=55a0b047808bbea79b8f8339f5eb5d27be35f8b641547309da0a52d83f3b255e
arm64glibc=55a0b047808bbea79b8f8339f5eb5d27be35f8b641547309da0a52d83f3b255e
arm64v1win=0816757e391f2eaf9a7bfcc293d0af0112047b661e7eb96716bd2cb8a997e330
arm64v1mingw=0816757e391f2eaf9a7bfcc293d0af0112047b661e7eb96716bd2cb8a997e330
arm64v1linux=55a0b047808bbea79b8f8339f5eb5d27be35f8b641547309da0a52d83f3b255e
arm64v1musl=55a0b047808bbea79b8f8339f5eb5d27be35f8b641547309da0a52d83f3b255e
arm64v1glibc=55a0b047808bbea79b8f8339f5eb5d27be35f8b641547309da0a52d83f3b255e
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

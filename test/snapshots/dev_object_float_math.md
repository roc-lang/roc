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
x64mac=75fbee1fb20bf755adef53685bad8987bc67707cffff94b3239fa9a3ff5f45dd
x64win=6de041567db513da7000c7fbe7715bdff9c8631b9afbd8183d698f2583d26c1d
x64mingw=6de041567db513da7000c7fbe7715bdff9c8631b9afbd8183d698f2583d26c1d
x64freebsd=ad9a2c0fee51782233c21b6de906669200c48ccf0fb754349bb96c2ba2734ec7
x64openbsd=4e0414906fe737ff8de9580902de5b71b3b02c3d8d25e66fd5909f7252a6598e
x64netbsd=54222d21739be22d1b4d79a845e0c7b6d8a4c10ac6859e1a84e3767723cfecbf
x64musl=54222d21739be22d1b4d79a845e0c7b6d8a4c10ac6859e1a84e3767723cfecbf
x64glibc=54222d21739be22d1b4d79a845e0c7b6d8a4c10ac6859e1a84e3767723cfecbf
x64linux=54222d21739be22d1b4d79a845e0c7b6d8a4c10ac6859e1a84e3767723cfecbf
x64elf=54222d21739be22d1b4d79a845e0c7b6d8a4c10ac6859e1a84e3767723cfecbf
x64v1mac=75fbee1fb20bf755adef53685bad8987bc67707cffff94b3239fa9a3ff5f45dd
x64v1win=6de041567db513da7000c7fbe7715bdff9c8631b9afbd8183d698f2583d26c1d
x64v1mingw=6de041567db513da7000c7fbe7715bdff9c8631b9afbd8183d698f2583d26c1d
x64v1freebsd=ad9a2c0fee51782233c21b6de906669200c48ccf0fb754349bb96c2ba2734ec7
x64v1openbsd=4e0414906fe737ff8de9580902de5b71b3b02c3d8d25e66fd5909f7252a6598e
x64v1netbsd=54222d21739be22d1b4d79a845e0c7b6d8a4c10ac6859e1a84e3767723cfecbf
x64v1musl=54222d21739be22d1b4d79a845e0c7b6d8a4c10ac6859e1a84e3767723cfecbf
x64v1glibc=54222d21739be22d1b4d79a845e0c7b6d8a4c10ac6859e1a84e3767723cfecbf
x64v1linux=54222d21739be22d1b4d79a845e0c7b6d8a4c10ac6859e1a84e3767723cfecbf
x64v1elf=54222d21739be22d1b4d79a845e0c7b6d8a4c10ac6859e1a84e3767723cfecbf
arm64mac=02d6d842a2bfe1ef7a129b9b8ef411c7480fa6a0be0fc7ca0cdb8cba00632625
arm64win=1d6a4bb62c7cc33170383e070634ce6108d36e7fbadf3e61529e55cfa24b4e49
arm64mingw=1d6a4bb62c7cc33170383e070634ce6108d36e7fbadf3e61529e55cfa24b4e49
arm64linux=825d042c78b7731696838d23d0d6f9bbc12bb1fb15db56ac66a41d3f59cbc2dd
arm64musl=825d042c78b7731696838d23d0d6f9bbc12bb1fb15db56ac66a41d3f59cbc2dd
arm64glibc=825d042c78b7731696838d23d0d6f9bbc12bb1fb15db56ac66a41d3f59cbc2dd
arm64v1win=1d6a4bb62c7cc33170383e070634ce6108d36e7fbadf3e61529e55cfa24b4e49
arm64v1mingw=1d6a4bb62c7cc33170383e070634ce6108d36e7fbadf3e61529e55cfa24b4e49
arm64v1linux=825d042c78b7731696838d23d0d6f9bbc12bb1fb15db56ac66a41d3f59cbc2dd
arm64v1musl=825d042c78b7731696838d23d0d6f9bbc12bb1fb15db56ac66a41d3f59cbc2dd
arm64v1glibc=825d042c78b7731696838d23d0d6f9bbc12bb1fb15db56ac66a41d3f59cbc2dd
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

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
x64mac=373932ed3796b5c7f746d337bd45e67991370d630440643a75bf2d9dde768743
x64win=05c356de85d9c4e63a76b5bf79873752cf46d40c6b0dc1a933d468856c76b103
x64mingw=05c356de85d9c4e63a76b5bf79873752cf46d40c6b0dc1a933d468856c76b103
x64freebsd=7355f89bdebddda7cd586c0b7961539d224ed684d0bb9cb9e14ca64420c37aef
x64openbsd=1a1d5065b5a8e194cc32aea5d8503af998af1b083b02f96f446c4d9de5788d5b
x64netbsd=ed7d7d573ae4d661438aef2a692b184e6db1cf6aa910488184ffafc80db9ff13
x64musl=ed7d7d573ae4d661438aef2a692b184e6db1cf6aa910488184ffafc80db9ff13
x64glibc=ed7d7d573ae4d661438aef2a692b184e6db1cf6aa910488184ffafc80db9ff13
x64linux=ed7d7d573ae4d661438aef2a692b184e6db1cf6aa910488184ffafc80db9ff13
x64elf=ed7d7d573ae4d661438aef2a692b184e6db1cf6aa910488184ffafc80db9ff13
x64v1mac=373932ed3796b5c7f746d337bd45e67991370d630440643a75bf2d9dde768743
x64v1win=05c356de85d9c4e63a76b5bf79873752cf46d40c6b0dc1a933d468856c76b103
x64v1mingw=05c356de85d9c4e63a76b5bf79873752cf46d40c6b0dc1a933d468856c76b103
x64v1freebsd=7355f89bdebddda7cd586c0b7961539d224ed684d0bb9cb9e14ca64420c37aef
x64v1openbsd=1a1d5065b5a8e194cc32aea5d8503af998af1b083b02f96f446c4d9de5788d5b
x64v1netbsd=ed7d7d573ae4d661438aef2a692b184e6db1cf6aa910488184ffafc80db9ff13
x64v1musl=ed7d7d573ae4d661438aef2a692b184e6db1cf6aa910488184ffafc80db9ff13
x64v1glibc=ed7d7d573ae4d661438aef2a692b184e6db1cf6aa910488184ffafc80db9ff13
x64v1linux=ed7d7d573ae4d661438aef2a692b184e6db1cf6aa910488184ffafc80db9ff13
x64v1elf=ed7d7d573ae4d661438aef2a692b184e6db1cf6aa910488184ffafc80db9ff13
arm64mac=7333394c4d8104b14e9338b02926748a1525b7db189e801588612c66f0df773b
arm64win=18d02d4ab90f6c5cfae96df9b403d51dd5b264bc89e7cd7db1aabb73f5fffd54
arm64mingw=18d02d4ab90f6c5cfae96df9b403d51dd5b264bc89e7cd7db1aabb73f5fffd54
arm64linux=737f223ce5999d2e3e308c33cbda8c898146e78aedf8294f5441ff98ec47efc1
arm64musl=737f223ce5999d2e3e308c33cbda8c898146e78aedf8294f5441ff98ec47efc1
arm64glibc=737f223ce5999d2e3e308c33cbda8c898146e78aedf8294f5441ff98ec47efc1
arm64v1win=18d02d4ab90f6c5cfae96df9b403d51dd5b264bc89e7cd7db1aabb73f5fffd54
arm64v1mingw=18d02d4ab90f6c5cfae96df9b403d51dd5b264bc89e7cd7db1aabb73f5fffd54
arm64v1linux=737f223ce5999d2e3e308c33cbda8c898146e78aedf8294f5441ff98ec47efc1
arm64v1musl=737f223ce5999d2e3e308c33cbda8c898146e78aedf8294f5441ff98ec47efc1
arm64v1glibc=737f223ce5999d2e3e308c33cbda8c898146e78aedf8294f5441ff98ec47efc1
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

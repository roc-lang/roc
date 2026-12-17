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
x64freebsd=446a1320204f37a7b9f1216012cd2355af244f5673924f45a9d41b186519c366
x64openbsd=df21c968842c98cc983debeb50b19d8094c3bd1461f8eafdd2098c1b1cebb7bf
x64netbsd=ef75da303fd4807fd20db4b0bceaa543d44773a27a98d4c4e82b999066e83193
x64musl=ef75da303fd4807fd20db4b0bceaa543d44773a27a98d4c4e82b999066e83193
x64glibc=ef75da303fd4807fd20db4b0bceaa543d44773a27a98d4c4e82b999066e83193
x64linux=ef75da303fd4807fd20db4b0bceaa543d44773a27a98d4c4e82b999066e83193
x64elf=ef75da303fd4807fd20db4b0bceaa543d44773a27a98d4c4e82b999066e83193
x64v1mac=1398c956bdae601d7e3eb3efebe8c1280a35e2b6c6a5d506d3f491d4bfe34bdf
x64v1win=8f98950ae500a1fa9bba63f8f89f79a2b2e00008e004b31a6b58e99ee0f5fb11
x64v1mingw=8f98950ae500a1fa9bba63f8f89f79a2b2e00008e004b31a6b58e99ee0f5fb11
x64v1freebsd=446a1320204f37a7b9f1216012cd2355af244f5673924f45a9d41b186519c366
x64v1openbsd=df21c968842c98cc983debeb50b19d8094c3bd1461f8eafdd2098c1b1cebb7bf
x64v1netbsd=ef75da303fd4807fd20db4b0bceaa543d44773a27a98d4c4e82b999066e83193
x64v1musl=ef75da303fd4807fd20db4b0bceaa543d44773a27a98d4c4e82b999066e83193
x64v1glibc=ef75da303fd4807fd20db4b0bceaa543d44773a27a98d4c4e82b999066e83193
x64v1linux=ef75da303fd4807fd20db4b0bceaa543d44773a27a98d4c4e82b999066e83193
x64v1elf=ef75da303fd4807fd20db4b0bceaa543d44773a27a98d4c4e82b999066e83193
arm64mac=5bb7be3f9e72a89b2109ab785eeac51b6397f755f2adf8313a7c94e7c12d3d4f
arm64win=5c03c2eea79fe399275bdb18a386964efbc7aeb9d8702ba8137ecfd256e09b34
arm64mingw=5c03c2eea79fe399275bdb18a386964efbc7aeb9d8702ba8137ecfd256e09b34
arm64linux=3054e642e7afe1c2f3888a5f4f299f2ce43626ede3d3f6c8b809da95ffd6c3ed
arm64musl=3054e642e7afe1c2f3888a5f4f299f2ce43626ede3d3f6c8b809da95ffd6c3ed
arm64glibc=3054e642e7afe1c2f3888a5f4f299f2ce43626ede3d3f6c8b809da95ffd6c3ed
arm64v1win=5c03c2eea79fe399275bdb18a386964efbc7aeb9d8702ba8137ecfd256e09b34
arm64v1mingw=5c03c2eea79fe399275bdb18a386964efbc7aeb9d8702ba8137ecfd256e09b34
arm64v1linux=3054e642e7afe1c2f3888a5f4f299f2ce43626ede3d3f6c8b809da95ffd6c3ed
arm64v1musl=3054e642e7afe1c2f3888a5f4f299f2ce43626ede3d3f6c8b809da95ffd6c3ed
arm64v1glibc=3054e642e7afe1c2f3888a5f4f299f2ce43626ede3d3f6c8b809da95ffd6c3ed
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

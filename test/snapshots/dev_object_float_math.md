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
x64mac=8a2a65cdd61d5cc94a109fc33035c829ce31bede081edb7c6bd4bdf3193c8c93
x64win=7d24b9e212c0a170570595dc18cc52197e97a272fe461025704fd39f569eef2a
x64mingw=7d24b9e212c0a170570595dc18cc52197e97a272fe461025704fd39f569eef2a
x64freebsd=cff7aafd1621863256d76d32103fa2899c34020dbb3d84a102b32f0b1852156e
x64openbsd=0a641fb730e8d3283a1dc13a3534c1f996c38d4e4a420c8d5575d3691e5bffea
x64netbsd=315f81ddc3f3df87e2d1e9d71774b2488939b844006f7279b56a317d0900ecfb
x64musl=315f81ddc3f3df87e2d1e9d71774b2488939b844006f7279b56a317d0900ecfb
x64glibc=315f81ddc3f3df87e2d1e9d71774b2488939b844006f7279b56a317d0900ecfb
x64linux=315f81ddc3f3df87e2d1e9d71774b2488939b844006f7279b56a317d0900ecfb
x64elf=315f81ddc3f3df87e2d1e9d71774b2488939b844006f7279b56a317d0900ecfb
x64v1mac=8a2a65cdd61d5cc94a109fc33035c829ce31bede081edb7c6bd4bdf3193c8c93
x64v1win=7d24b9e212c0a170570595dc18cc52197e97a272fe461025704fd39f569eef2a
x64v1mingw=7d24b9e212c0a170570595dc18cc52197e97a272fe461025704fd39f569eef2a
x64v1freebsd=cff7aafd1621863256d76d32103fa2899c34020dbb3d84a102b32f0b1852156e
x64v1openbsd=0a641fb730e8d3283a1dc13a3534c1f996c38d4e4a420c8d5575d3691e5bffea
x64v1netbsd=315f81ddc3f3df87e2d1e9d71774b2488939b844006f7279b56a317d0900ecfb
x64v1musl=315f81ddc3f3df87e2d1e9d71774b2488939b844006f7279b56a317d0900ecfb
x64v1glibc=315f81ddc3f3df87e2d1e9d71774b2488939b844006f7279b56a317d0900ecfb
x64v1linux=315f81ddc3f3df87e2d1e9d71774b2488939b844006f7279b56a317d0900ecfb
x64v1elf=315f81ddc3f3df87e2d1e9d71774b2488939b844006f7279b56a317d0900ecfb
arm64mac=b0505e507dff24c243cb5d3d9300fed7b29f25bafb5522450dadbadece8cdae9
arm64win=a3cab2422eaaeba4c67e6d56672146cb1eae05069027681bd3086a4b4ae018dd
arm64mingw=a3cab2422eaaeba4c67e6d56672146cb1eae05069027681bd3086a4b4ae018dd
arm64linux=e9ba6f0e0b84d454fd80e5d4e4e8b426d516729f0d354cfe6367057663a59138
arm64musl=e9ba6f0e0b84d454fd80e5d4e4e8b426d516729f0d354cfe6367057663a59138
arm64glibc=e9ba6f0e0b84d454fd80e5d4e4e8b426d516729f0d354cfe6367057663a59138
arm64v1win=a3cab2422eaaeba4c67e6d56672146cb1eae05069027681bd3086a4b4ae018dd
arm64v1mingw=a3cab2422eaaeba4c67e6d56672146cb1eae05069027681bd3086a4b4ae018dd
arm64v1linux=e9ba6f0e0b84d454fd80e5d4e4e8b426d516729f0d354cfe6367057663a59138
arm64v1musl=e9ba6f0e0b84d454fd80e5d4e4e8b426d516729f0d354cfe6367057663a59138
arm64v1glibc=e9ba6f0e0b84d454fd80e5d4e4e8b426d516729f0d354cfe6367057663a59138
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

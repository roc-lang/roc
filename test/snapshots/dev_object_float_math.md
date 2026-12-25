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
x64mac=9b9536277fd939f47854fab5ea73f6977cab36755a451b93bd6c4b88273c05d3
x64win=6c2e28ee631fe26ac9968b8624d7d4731b3e93cb6371175ff556090914d4747f
x64mingw=6c2e28ee631fe26ac9968b8624d7d4731b3e93cb6371175ff556090914d4747f
x64freebsd=1ca52fe5256f33bc785ab57bd135054fec2dc3d4a133f6623b28ae2a500e21ec
x64openbsd=0a662cb156248ec74bcd2e25d76e2412457e9fb11374b4e1546990f0bba86aab
x64netbsd=4325efc7c7606f579796ce64229e23ba7abc70839c2806f2b229ba87eb065036
x64musl=4325efc7c7606f579796ce64229e23ba7abc70839c2806f2b229ba87eb065036
x64glibc=4325efc7c7606f579796ce64229e23ba7abc70839c2806f2b229ba87eb065036
x64linux=4325efc7c7606f579796ce64229e23ba7abc70839c2806f2b229ba87eb065036
x64elf=4325efc7c7606f579796ce64229e23ba7abc70839c2806f2b229ba87eb065036
x64v1mac=9b9536277fd939f47854fab5ea73f6977cab36755a451b93bd6c4b88273c05d3
x64v1win=6c2e28ee631fe26ac9968b8624d7d4731b3e93cb6371175ff556090914d4747f
x64v1mingw=6c2e28ee631fe26ac9968b8624d7d4731b3e93cb6371175ff556090914d4747f
x64v1freebsd=1ca52fe5256f33bc785ab57bd135054fec2dc3d4a133f6623b28ae2a500e21ec
x64v1openbsd=0a662cb156248ec74bcd2e25d76e2412457e9fb11374b4e1546990f0bba86aab
x64v1netbsd=4325efc7c7606f579796ce64229e23ba7abc70839c2806f2b229ba87eb065036
x64v1musl=4325efc7c7606f579796ce64229e23ba7abc70839c2806f2b229ba87eb065036
x64v1glibc=4325efc7c7606f579796ce64229e23ba7abc70839c2806f2b229ba87eb065036
x64v1linux=4325efc7c7606f579796ce64229e23ba7abc70839c2806f2b229ba87eb065036
x64v1elf=4325efc7c7606f579796ce64229e23ba7abc70839c2806f2b229ba87eb065036
arm64mac=d94b24dc9f4dd8549a0d42e1822a3eaec156d492927401ff0122d7efae5463d0
arm64win=bfb49df7ffd1587455cf8bc617205987790d9e45422c4100452f90694ac02031
arm64mingw=bfb49df7ffd1587455cf8bc617205987790d9e45422c4100452f90694ac02031
arm64linux=1757d2b036df39b9ca8f2e7c7420e79b6a4083c0877d5e42b3f8b085bc6975c3
arm64musl=1757d2b036df39b9ca8f2e7c7420e79b6a4083c0877d5e42b3f8b085bc6975c3
arm64glibc=1757d2b036df39b9ca8f2e7c7420e79b6a4083c0877d5e42b3f8b085bc6975c3
arm64v1win=bfb49df7ffd1587455cf8bc617205987790d9e45422c4100452f90694ac02031
arm64v1mingw=bfb49df7ffd1587455cf8bc617205987790d9e45422c4100452f90694ac02031
arm64v1linux=1757d2b036df39b9ca8f2e7c7420e79b6a4083c0877d5e42b3f8b085bc6975c3
arm64v1musl=1757d2b036df39b9ca8f2e7c7420e79b6a4083c0877d5e42b3f8b085bc6975c3
arm64v1glibc=1757d2b036df39b9ca8f2e7c7420e79b6a4083c0877d5e42b3f8b085bc6975c3
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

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
x64mac=47fa04a40ce1be0522d2d3e40e70470cf90bcca2e3b9f89b212b8f3401797f35
x64win=354588a9887b62004a036bbdda01eed87e8c4a66d7ce2f867e08cad32cb7936b
x64mingw=354588a9887b62004a036bbdda01eed87e8c4a66d7ce2f867e08cad32cb7936b
x64freebsd=ebf929c3e192332ed2eb031fe4976fb0e24e3e4260eb0521d18ef6b5af972362
x64openbsd=bfa2074aa86ce777de05f5c49a0bc7384add5701ca3511f25a3d774c00b8d34c
x64netbsd=deec09bc649e2a25fedc6be46e323fe6bfe79044dc15e0237b76a479fd4b69b6
x64musl=deec09bc649e2a25fedc6be46e323fe6bfe79044dc15e0237b76a479fd4b69b6
x64glibc=deec09bc649e2a25fedc6be46e323fe6bfe79044dc15e0237b76a479fd4b69b6
x64linux=deec09bc649e2a25fedc6be46e323fe6bfe79044dc15e0237b76a479fd4b69b6
x64elf=deec09bc649e2a25fedc6be46e323fe6bfe79044dc15e0237b76a479fd4b69b6
x64v1mac=47fa04a40ce1be0522d2d3e40e70470cf90bcca2e3b9f89b212b8f3401797f35
x64v1win=354588a9887b62004a036bbdda01eed87e8c4a66d7ce2f867e08cad32cb7936b
x64v1mingw=354588a9887b62004a036bbdda01eed87e8c4a66d7ce2f867e08cad32cb7936b
x64v1freebsd=ebf929c3e192332ed2eb031fe4976fb0e24e3e4260eb0521d18ef6b5af972362
x64v1openbsd=bfa2074aa86ce777de05f5c49a0bc7384add5701ca3511f25a3d774c00b8d34c
x64v1netbsd=deec09bc649e2a25fedc6be46e323fe6bfe79044dc15e0237b76a479fd4b69b6
x64v1musl=deec09bc649e2a25fedc6be46e323fe6bfe79044dc15e0237b76a479fd4b69b6
x64v1glibc=deec09bc649e2a25fedc6be46e323fe6bfe79044dc15e0237b76a479fd4b69b6
x64v1linux=deec09bc649e2a25fedc6be46e323fe6bfe79044dc15e0237b76a479fd4b69b6
x64v1elf=deec09bc649e2a25fedc6be46e323fe6bfe79044dc15e0237b76a479fd4b69b6
arm64mac=b1aca15d78a32686b659004c8895329a7813d814236572cbdcf9c62a2bc6a2df
arm64win=74459c3919c64ee7c8556036a101c5b87dc1f20d3536e74c3cecf7d1a890e90d
arm64mingw=74459c3919c64ee7c8556036a101c5b87dc1f20d3536e74c3cecf7d1a890e90d
arm64linux=a02896909c1d093f5f6f5ce6dd1b2ad3c123487f22072df5b31aaa46c836fed5
arm64musl=a02896909c1d093f5f6f5ce6dd1b2ad3c123487f22072df5b31aaa46c836fed5
arm64glibc=a02896909c1d093f5f6f5ce6dd1b2ad3c123487f22072df5b31aaa46c836fed5
arm64v1win=74459c3919c64ee7c8556036a101c5b87dc1f20d3536e74c3cecf7d1a890e90d
arm64v1mingw=74459c3919c64ee7c8556036a101c5b87dc1f20d3536e74c3cecf7d1a890e90d
arm64v1linux=a02896909c1d093f5f6f5ce6dd1b2ad3c123487f22072df5b31aaa46c836fed5
arm64v1musl=a02896909c1d093f5f6f5ce6dd1b2ad3c123487f22072df5b31aaa46c836fed5
arm64v1glibc=a02896909c1d093f5f6f5ce6dd1b2ad3c123487f22072df5b31aaa46c836fed5
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
arm32cortexm0plus=NOT_IMPLEMENTED
arm32cortexm33=NOT_IMPLEMENTED
riscv32hazard3=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

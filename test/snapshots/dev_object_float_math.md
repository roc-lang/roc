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
x64mac=374b8e576736539723c6bae851477b6949a2a58039110840d5cc68affb8e175f
x64win=d4acbc3929bd96800cd6a305c530e5aa23e275fb5253dc7c1bb21ae06df481c7
x64mingw=d4acbc3929bd96800cd6a305c530e5aa23e275fb5253dc7c1bb21ae06df481c7
x64freebsd=f2a308e1ef7fe5a4b469c508132cd2ace777769ba8595f9b59421720417a5755
x64openbsd=5ad294d10395a8fd2cae388b6a9db5956f17be5c174070f1ff1fc43cd2a9839d
x64netbsd=7fd35b614bdac67c3a4bda20b57ce4723151c3fdc8f46ee1f21569195b0b3853
x64musl=7fd35b614bdac67c3a4bda20b57ce4723151c3fdc8f46ee1f21569195b0b3853
x64glibc=7fd35b614bdac67c3a4bda20b57ce4723151c3fdc8f46ee1f21569195b0b3853
x64linux=7fd35b614bdac67c3a4bda20b57ce4723151c3fdc8f46ee1f21569195b0b3853
x64elf=7fd35b614bdac67c3a4bda20b57ce4723151c3fdc8f46ee1f21569195b0b3853
x64v1mac=374b8e576736539723c6bae851477b6949a2a58039110840d5cc68affb8e175f
x64v1win=d4acbc3929bd96800cd6a305c530e5aa23e275fb5253dc7c1bb21ae06df481c7
x64v1mingw=d4acbc3929bd96800cd6a305c530e5aa23e275fb5253dc7c1bb21ae06df481c7
x64v1freebsd=f2a308e1ef7fe5a4b469c508132cd2ace777769ba8595f9b59421720417a5755
x64v1openbsd=5ad294d10395a8fd2cae388b6a9db5956f17be5c174070f1ff1fc43cd2a9839d
x64v1netbsd=7fd35b614bdac67c3a4bda20b57ce4723151c3fdc8f46ee1f21569195b0b3853
x64v1musl=7fd35b614bdac67c3a4bda20b57ce4723151c3fdc8f46ee1f21569195b0b3853
x64v1glibc=7fd35b614bdac67c3a4bda20b57ce4723151c3fdc8f46ee1f21569195b0b3853
x64v1linux=7fd35b614bdac67c3a4bda20b57ce4723151c3fdc8f46ee1f21569195b0b3853
x64v1elf=7fd35b614bdac67c3a4bda20b57ce4723151c3fdc8f46ee1f21569195b0b3853
arm64mac=31e50493c221e17deea0bc09a678b6820b00f269e5f0d40e7f0bd25b1f99322c
arm64win=15f5d5378d67f7a3c9bc5012fa5149d8965c9f4aae7603126961e209c7edfb85
arm64mingw=15f5d5378d67f7a3c9bc5012fa5149d8965c9f4aae7603126961e209c7edfb85
arm64linux=11a2b2806ff8ac0db5d5ea29bfb0d2d425d02662f649e3aec80467dd1933e556
arm64musl=11a2b2806ff8ac0db5d5ea29bfb0d2d425d02662f649e3aec80467dd1933e556
arm64glibc=11a2b2806ff8ac0db5d5ea29bfb0d2d425d02662f649e3aec80467dd1933e556
arm64v1win=15f5d5378d67f7a3c9bc5012fa5149d8965c9f4aae7603126961e209c7edfb85
arm64v1mingw=15f5d5378d67f7a3c9bc5012fa5149d8965c9f4aae7603126961e209c7edfb85
arm64v1linux=11a2b2806ff8ac0db5d5ea29bfb0d2d425d02662f649e3aec80467dd1933e556
arm64v1musl=11a2b2806ff8ac0db5d5ea29bfb0d2d425d02662f649e3aec80467dd1933e556
arm64v1glibc=11a2b2806ff8ac0db5d5ea29bfb0d2d425d02662f649e3aec80467dd1933e556
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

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
x64mac=3bf101937ced9f78e50d536409e28f1a1a5786f6f4e66c7595adcc9b996bc3fe
x64win=a2611f0fbf9e6d5a8084f6581ef5a90605de3a32c3e687b496fb583ac8bdd34a
x64mingw=a2611f0fbf9e6d5a8084f6581ef5a90605de3a32c3e687b496fb583ac8bdd34a
x64freebsd=53ea7c3e88da85ee3d5df3f5a1e6dc63b34cb5abce9fee00047ec49f9c421844
x64openbsd=d9e2e913a987bc4203f1ec64fedb5a775ea39df3c7f626fa7237384e7d75d65d
x64netbsd=fdaa15dd2a8eddb67c4478e9597c4dd6c67b4a101b4a7b60a32d4ebc4e12b582
x64musl=fdaa15dd2a8eddb67c4478e9597c4dd6c67b4a101b4a7b60a32d4ebc4e12b582
x64glibc=fdaa15dd2a8eddb67c4478e9597c4dd6c67b4a101b4a7b60a32d4ebc4e12b582
x64linux=fdaa15dd2a8eddb67c4478e9597c4dd6c67b4a101b4a7b60a32d4ebc4e12b582
x64elf=fdaa15dd2a8eddb67c4478e9597c4dd6c67b4a101b4a7b60a32d4ebc4e12b582
x64v1mac=3bf101937ced9f78e50d536409e28f1a1a5786f6f4e66c7595adcc9b996bc3fe
x64v1win=a2611f0fbf9e6d5a8084f6581ef5a90605de3a32c3e687b496fb583ac8bdd34a
x64v1mingw=a2611f0fbf9e6d5a8084f6581ef5a90605de3a32c3e687b496fb583ac8bdd34a
x64v1freebsd=53ea7c3e88da85ee3d5df3f5a1e6dc63b34cb5abce9fee00047ec49f9c421844
x64v1openbsd=d9e2e913a987bc4203f1ec64fedb5a775ea39df3c7f626fa7237384e7d75d65d
x64v1netbsd=fdaa15dd2a8eddb67c4478e9597c4dd6c67b4a101b4a7b60a32d4ebc4e12b582
x64v1musl=fdaa15dd2a8eddb67c4478e9597c4dd6c67b4a101b4a7b60a32d4ebc4e12b582
x64v1glibc=fdaa15dd2a8eddb67c4478e9597c4dd6c67b4a101b4a7b60a32d4ebc4e12b582
x64v1linux=fdaa15dd2a8eddb67c4478e9597c4dd6c67b4a101b4a7b60a32d4ebc4e12b582
x64v1elf=fdaa15dd2a8eddb67c4478e9597c4dd6c67b4a101b4a7b60a32d4ebc4e12b582
arm64mac=6e6e59989785b5a7518b653e3378b0bce2f679192fe258cc357b3cf2e9576cca
arm64win=536385eb32c904bc578696e071f3053730a2b88e1d57bf8bf0990bd79d77354d
arm64mingw=536385eb32c904bc578696e071f3053730a2b88e1d57bf8bf0990bd79d77354d
arm64linux=eb582afccb774b6d2d17e6394df8fe81755e1fa6c4e7f65083a61eafd1bfb59c
arm64musl=eb582afccb774b6d2d17e6394df8fe81755e1fa6c4e7f65083a61eafd1bfb59c
arm64glibc=eb582afccb774b6d2d17e6394df8fe81755e1fa6c4e7f65083a61eafd1bfb59c
arm64v1win=536385eb32c904bc578696e071f3053730a2b88e1d57bf8bf0990bd79d77354d
arm64v1mingw=536385eb32c904bc578696e071f3053730a2b88e1d57bf8bf0990bd79d77354d
arm64v1linux=eb582afccb774b6d2d17e6394df8fe81755e1fa6c4e7f65083a61eafd1bfb59c
arm64v1musl=eb582afccb774b6d2d17e6394df8fe81755e1fa6c4e7f65083a61eafd1bfb59c
arm64v1glibc=eb582afccb774b6d2d17e6394df8fe81755e1fa6c4e7f65083a61eafd1bfb59c
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

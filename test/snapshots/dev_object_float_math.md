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
x64mac=6edddd6cfa5ae62113a47c610d78003eb6e2ec446db7b4ce9e02132a1d54e9d2
x64win=16a7a143d800529dfa49c66b48be826859a032f6a79561d2fc60b010ac232ae1
x64mingw=16a7a143d800529dfa49c66b48be826859a032f6a79561d2fc60b010ac232ae1
x64freebsd=add66c85975858a324565be4af46290ed10311796f66422452d42197e860ed4a
x64openbsd=5cde9f5e66a36130f0520344d52611868dff5e2178d76f7ae2ecdf15d096304f
x64netbsd=a6e3b3f10b9ee1bf04584158c7a22628105afd30e0157ec52ad91274da4005ae
x64musl=a6e3b3f10b9ee1bf04584158c7a22628105afd30e0157ec52ad91274da4005ae
x64glibc=a6e3b3f10b9ee1bf04584158c7a22628105afd30e0157ec52ad91274da4005ae
x64linux=a6e3b3f10b9ee1bf04584158c7a22628105afd30e0157ec52ad91274da4005ae
x64elf=a6e3b3f10b9ee1bf04584158c7a22628105afd30e0157ec52ad91274da4005ae
x64v1mac=6edddd6cfa5ae62113a47c610d78003eb6e2ec446db7b4ce9e02132a1d54e9d2
x64v1win=16a7a143d800529dfa49c66b48be826859a032f6a79561d2fc60b010ac232ae1
x64v1mingw=16a7a143d800529dfa49c66b48be826859a032f6a79561d2fc60b010ac232ae1
x64v1freebsd=add66c85975858a324565be4af46290ed10311796f66422452d42197e860ed4a
x64v1openbsd=5cde9f5e66a36130f0520344d52611868dff5e2178d76f7ae2ecdf15d096304f
x64v1netbsd=a6e3b3f10b9ee1bf04584158c7a22628105afd30e0157ec52ad91274da4005ae
x64v1musl=a6e3b3f10b9ee1bf04584158c7a22628105afd30e0157ec52ad91274da4005ae
x64v1glibc=a6e3b3f10b9ee1bf04584158c7a22628105afd30e0157ec52ad91274da4005ae
x64v1linux=a6e3b3f10b9ee1bf04584158c7a22628105afd30e0157ec52ad91274da4005ae
x64v1elf=a6e3b3f10b9ee1bf04584158c7a22628105afd30e0157ec52ad91274da4005ae
arm64mac=e94c160ec890d43deb2b1e3287ef884a2f4c22aa7e6c6e6f37bac14c6ff9d749
arm64win=72ad8c34db4acdbcd719f7265b27965bfa7fe54d07f7355e15e13195eb429415
arm64mingw=72ad8c34db4acdbcd719f7265b27965bfa7fe54d07f7355e15e13195eb429415
arm64linux=6027b3d2553c6c4d58916b2b855cff3ed06046f049d9355aab9d223166d67c44
arm64musl=6027b3d2553c6c4d58916b2b855cff3ed06046f049d9355aab9d223166d67c44
arm64glibc=6027b3d2553c6c4d58916b2b855cff3ed06046f049d9355aab9d223166d67c44
arm64v1win=72ad8c34db4acdbcd719f7265b27965bfa7fe54d07f7355e15e13195eb429415
arm64v1mingw=72ad8c34db4acdbcd719f7265b27965bfa7fe54d07f7355e15e13195eb429415
arm64v1linux=6027b3d2553c6c4d58916b2b855cff3ed06046f049d9355aab9d223166d67c44
arm64v1musl=6027b3d2553c6c4d58916b2b855cff3ed06046f049d9355aab9d223166d67c44
arm64v1glibc=6027b3d2553c6c4d58916b2b855cff3ed06046f049d9355aab9d223166d67c44
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

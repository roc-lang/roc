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
x64mac=9abb31ae60cd096c13d7ab53c7b263a4aeb2b38bbbbebe963b6c6426579a23e6
x64win=946598bd78bc6a24fe38799a42e33ac05830b36f6a2f214621ef5581f758a806
x64mingw=946598bd78bc6a24fe38799a42e33ac05830b36f6a2f214621ef5581f758a806
x64freebsd=9834cd4055eecfa26fc6f4aa3116b136adf137af1638d3519416962328dd2e73
x64openbsd=23f7ce78661ff8aac165d2dd885a94580ad37de5e5e6c753bfcf9d1bb7b9ed54
x64netbsd=03aa7f0eec061c1ec8dab8d3d715d04ba77c7264ed96f0b93141dff0a9d1fd53
x64musl=03aa7f0eec061c1ec8dab8d3d715d04ba77c7264ed96f0b93141dff0a9d1fd53
x64glibc=03aa7f0eec061c1ec8dab8d3d715d04ba77c7264ed96f0b93141dff0a9d1fd53
x64linux=03aa7f0eec061c1ec8dab8d3d715d04ba77c7264ed96f0b93141dff0a9d1fd53
x64elf=03aa7f0eec061c1ec8dab8d3d715d04ba77c7264ed96f0b93141dff0a9d1fd53
x64v1mac=9abb31ae60cd096c13d7ab53c7b263a4aeb2b38bbbbebe963b6c6426579a23e6
x64v1win=946598bd78bc6a24fe38799a42e33ac05830b36f6a2f214621ef5581f758a806
x64v1mingw=946598bd78bc6a24fe38799a42e33ac05830b36f6a2f214621ef5581f758a806
x64v1freebsd=9834cd4055eecfa26fc6f4aa3116b136adf137af1638d3519416962328dd2e73
x64v1openbsd=23f7ce78661ff8aac165d2dd885a94580ad37de5e5e6c753bfcf9d1bb7b9ed54
x64v1netbsd=03aa7f0eec061c1ec8dab8d3d715d04ba77c7264ed96f0b93141dff0a9d1fd53
x64v1musl=03aa7f0eec061c1ec8dab8d3d715d04ba77c7264ed96f0b93141dff0a9d1fd53
x64v1glibc=03aa7f0eec061c1ec8dab8d3d715d04ba77c7264ed96f0b93141dff0a9d1fd53
x64v1linux=03aa7f0eec061c1ec8dab8d3d715d04ba77c7264ed96f0b93141dff0a9d1fd53
x64v1elf=03aa7f0eec061c1ec8dab8d3d715d04ba77c7264ed96f0b93141dff0a9d1fd53
arm64mac=8897f982cff970bc13422cd9f0c7fd25507953531d4646e729ba165bca13b89d
arm64win=c82cbfbe63c985749e94b5f6a62674ccef517e432a6db661342797cdcdffd19b
arm64mingw=c82cbfbe63c985749e94b5f6a62674ccef517e432a6db661342797cdcdffd19b
arm64linux=675cf1b2148646a15e3ca6cdfbb2f07c9e515444276ef139a8cc8a1585595f4f
arm64musl=675cf1b2148646a15e3ca6cdfbb2f07c9e515444276ef139a8cc8a1585595f4f
arm64glibc=675cf1b2148646a15e3ca6cdfbb2f07c9e515444276ef139a8cc8a1585595f4f
arm64v1win=c82cbfbe63c985749e94b5f6a62674ccef517e432a6db661342797cdcdffd19b
arm64v1mingw=c82cbfbe63c985749e94b5f6a62674ccef517e432a6db661342797cdcdffd19b
arm64v1linux=675cf1b2148646a15e3ca6cdfbb2f07c9e515444276ef139a8cc8a1585595f4f
arm64v1musl=675cf1b2148646a15e3ca6cdfbb2f07c9e515444276ef139a8cc8a1585595f4f
arm64v1glibc=675cf1b2148646a15e3ca6cdfbb2f07c9e515444276ef139a8cc8a1585595f4f
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

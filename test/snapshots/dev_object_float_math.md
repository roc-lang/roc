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
x64mac=89650e85c2f0eb8a5721d4777fe51507d1ec24a22c590d176b70179891bd97db
x64win=95f92655945fbd4c786f78542d89040ef64dd96d9f1300c0584780df2d23ba7e
x64mingw=95f92655945fbd4c786f78542d89040ef64dd96d9f1300c0584780df2d23ba7e
x64freebsd=0b8c266c7032a1ebe81f96dc7c023618c36a92c28e49a9458473a89a6e33441a
x64openbsd=505b0181ea5e59415a5111c61942cde4cba0f88816b92c06194e879bed813191
x64netbsd=7f5c42b392850be972deb30cfba95ad53ddfaf8d68928e68ad24ab6b0cabe793
x64musl=7f5c42b392850be972deb30cfba95ad53ddfaf8d68928e68ad24ab6b0cabe793
x64glibc=7f5c42b392850be972deb30cfba95ad53ddfaf8d68928e68ad24ab6b0cabe793
x64linux=7f5c42b392850be972deb30cfba95ad53ddfaf8d68928e68ad24ab6b0cabe793
x64elf=7f5c42b392850be972deb30cfba95ad53ddfaf8d68928e68ad24ab6b0cabe793
x64v1mac=89650e85c2f0eb8a5721d4777fe51507d1ec24a22c590d176b70179891bd97db
x64v1win=95f92655945fbd4c786f78542d89040ef64dd96d9f1300c0584780df2d23ba7e
x64v1mingw=95f92655945fbd4c786f78542d89040ef64dd96d9f1300c0584780df2d23ba7e
x64v1freebsd=0b8c266c7032a1ebe81f96dc7c023618c36a92c28e49a9458473a89a6e33441a
x64v1openbsd=505b0181ea5e59415a5111c61942cde4cba0f88816b92c06194e879bed813191
x64v1netbsd=7f5c42b392850be972deb30cfba95ad53ddfaf8d68928e68ad24ab6b0cabe793
x64v1musl=7f5c42b392850be972deb30cfba95ad53ddfaf8d68928e68ad24ab6b0cabe793
x64v1glibc=7f5c42b392850be972deb30cfba95ad53ddfaf8d68928e68ad24ab6b0cabe793
x64v1linux=7f5c42b392850be972deb30cfba95ad53ddfaf8d68928e68ad24ab6b0cabe793
x64v1elf=7f5c42b392850be972deb30cfba95ad53ddfaf8d68928e68ad24ab6b0cabe793
arm64mac=26c02d3dd1b2d3481291bf2251e8d662cbc7413d8eae7002ccb954bc4e12c340
arm64win=44e3e10f52fd9c163733c77ff48967d0a38d1f03eab15c7e4ad095a87fa2e96a
arm64mingw=44e3e10f52fd9c163733c77ff48967d0a38d1f03eab15c7e4ad095a87fa2e96a
arm64linux=d908a6f2999b709f5d94698f29509c510e5f3e364813ce57fe7c06e3fa608395
arm64musl=d908a6f2999b709f5d94698f29509c510e5f3e364813ce57fe7c06e3fa608395
arm64glibc=d908a6f2999b709f5d94698f29509c510e5f3e364813ce57fe7c06e3fa608395
arm64v1win=44e3e10f52fd9c163733c77ff48967d0a38d1f03eab15c7e4ad095a87fa2e96a
arm64v1mingw=44e3e10f52fd9c163733c77ff48967d0a38d1f03eab15c7e4ad095a87fa2e96a
arm64v1linux=d908a6f2999b709f5d94698f29509c510e5f3e364813ce57fe7c06e3fa608395
arm64v1musl=d908a6f2999b709f5d94698f29509c510e5f3e364813ce57fe7c06e3fa608395
arm64v1glibc=d908a6f2999b709f5d94698f29509c510e5f3e364813ce57fe7c06e3fa608395
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

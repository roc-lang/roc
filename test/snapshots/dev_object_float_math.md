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
x64mac=a311ad583faa7e1b3b6e15dc285fbe6e424d28c3bd6e9de89b22421d8dacab32
x64win=d59533dee8ca980a121374a27cff84968f5296fdb02cd71879c9ff02decff516
x64mingw=d59533dee8ca980a121374a27cff84968f5296fdb02cd71879c9ff02decff516
x64freebsd=ae95eb3d0f43fd38d7fb9a4e220945148d1d3f904c17a691d711b3e33de80f30
x64openbsd=58c757f1ac4a42880eab2d9118af328b32d3f1c8c5852324cd003de737140a27
x64netbsd=9696602080950a7b1a1686333cb9ae74476ed6029ca43011cffc16efbdee9c63
x64musl=9696602080950a7b1a1686333cb9ae74476ed6029ca43011cffc16efbdee9c63
x64glibc=9696602080950a7b1a1686333cb9ae74476ed6029ca43011cffc16efbdee9c63
x64linux=9696602080950a7b1a1686333cb9ae74476ed6029ca43011cffc16efbdee9c63
x64elf=9696602080950a7b1a1686333cb9ae74476ed6029ca43011cffc16efbdee9c63
x64v1mac=a311ad583faa7e1b3b6e15dc285fbe6e424d28c3bd6e9de89b22421d8dacab32
x64v1win=d59533dee8ca980a121374a27cff84968f5296fdb02cd71879c9ff02decff516
x64v1mingw=d59533dee8ca980a121374a27cff84968f5296fdb02cd71879c9ff02decff516
x64v1freebsd=ae95eb3d0f43fd38d7fb9a4e220945148d1d3f904c17a691d711b3e33de80f30
x64v1openbsd=58c757f1ac4a42880eab2d9118af328b32d3f1c8c5852324cd003de737140a27
x64v1netbsd=9696602080950a7b1a1686333cb9ae74476ed6029ca43011cffc16efbdee9c63
x64v1musl=9696602080950a7b1a1686333cb9ae74476ed6029ca43011cffc16efbdee9c63
x64v1glibc=9696602080950a7b1a1686333cb9ae74476ed6029ca43011cffc16efbdee9c63
x64v1linux=9696602080950a7b1a1686333cb9ae74476ed6029ca43011cffc16efbdee9c63
x64v1elf=9696602080950a7b1a1686333cb9ae74476ed6029ca43011cffc16efbdee9c63
arm64mac=57df58731c15e4794b8612f059bd2a60564a91ce5b0d0c46c4bebba85f999b82
arm64win=bd0e8709d4736418cf9b5cdfb7760b0ab62be92554bdc66a9b2a7e01bb9e59f4
arm64mingw=bd0e8709d4736418cf9b5cdfb7760b0ab62be92554bdc66a9b2a7e01bb9e59f4
arm64linux=2bd038316c6a4499c51c8030a115b89822913d71bcec8ad35db999f7e033ef7c
arm64musl=2bd038316c6a4499c51c8030a115b89822913d71bcec8ad35db999f7e033ef7c
arm64glibc=2bd038316c6a4499c51c8030a115b89822913d71bcec8ad35db999f7e033ef7c
arm64v1win=bd0e8709d4736418cf9b5cdfb7760b0ab62be92554bdc66a9b2a7e01bb9e59f4
arm64v1mingw=bd0e8709d4736418cf9b5cdfb7760b0ab62be92554bdc66a9b2a7e01bb9e59f4
arm64v1linux=2bd038316c6a4499c51c8030a115b89822913d71bcec8ad35db999f7e033ef7c
arm64v1musl=2bd038316c6a4499c51c8030a115b89822913d71bcec8ad35db999f7e033ef7c
arm64v1glibc=2bd038316c6a4499c51c8030a115b89822913d71bcec8ad35db999f7e033ef7c
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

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
x64mac=498987cc8038f44fac8b86b5d49c5dbd64ca8d9cd30fbc40332b64f62e6aee78
x64win=fb11bf4f1d9e91ef4a85c065b3eefac8b8badf2f4580d7c3914700976b570486
x64mingw=fb11bf4f1d9e91ef4a85c065b3eefac8b8badf2f4580d7c3914700976b570486
x64freebsd=4c3bb19788b78253dd293aec63912999452b6cdb783b58574dfe931dda63eb7d
x64openbsd=c3b5cffb4402e98b58124d5b1148e5a4e4575320126adcbfaf213c16d579d3b5
x64netbsd=e03e13500623fa4d3d98f075c8fd1ae89b1023dbabeb1515eaedbee064b0c4d3
x64musl=e03e13500623fa4d3d98f075c8fd1ae89b1023dbabeb1515eaedbee064b0c4d3
x64glibc=e03e13500623fa4d3d98f075c8fd1ae89b1023dbabeb1515eaedbee064b0c4d3
x64linux=e03e13500623fa4d3d98f075c8fd1ae89b1023dbabeb1515eaedbee064b0c4d3
x64elf=e03e13500623fa4d3d98f075c8fd1ae89b1023dbabeb1515eaedbee064b0c4d3
x64v1mac=498987cc8038f44fac8b86b5d49c5dbd64ca8d9cd30fbc40332b64f62e6aee78
x64v1win=fb11bf4f1d9e91ef4a85c065b3eefac8b8badf2f4580d7c3914700976b570486
x64v1mingw=fb11bf4f1d9e91ef4a85c065b3eefac8b8badf2f4580d7c3914700976b570486
x64v1freebsd=4c3bb19788b78253dd293aec63912999452b6cdb783b58574dfe931dda63eb7d
x64v1openbsd=c3b5cffb4402e98b58124d5b1148e5a4e4575320126adcbfaf213c16d579d3b5
x64v1netbsd=e03e13500623fa4d3d98f075c8fd1ae89b1023dbabeb1515eaedbee064b0c4d3
x64v1musl=e03e13500623fa4d3d98f075c8fd1ae89b1023dbabeb1515eaedbee064b0c4d3
x64v1glibc=e03e13500623fa4d3d98f075c8fd1ae89b1023dbabeb1515eaedbee064b0c4d3
x64v1linux=e03e13500623fa4d3d98f075c8fd1ae89b1023dbabeb1515eaedbee064b0c4d3
x64v1elf=e03e13500623fa4d3d98f075c8fd1ae89b1023dbabeb1515eaedbee064b0c4d3
arm64mac=b9e12b9a85e4ccafcb8f42a03aceaf770b8ed37f38c58657d072cb5d851f2f31
arm64win=da0c15cb8589d1a7e06b40f4234ec9cc686a770676d0c5e2403fc3b2fd0c4f36
arm64mingw=da0c15cb8589d1a7e06b40f4234ec9cc686a770676d0c5e2403fc3b2fd0c4f36
arm64linux=f2f11596d60ca5f332dbe1e6c5390dce75388d7e68f46ce22ab5c4e80c150c38
arm64musl=f2f11596d60ca5f332dbe1e6c5390dce75388d7e68f46ce22ab5c4e80c150c38
arm64glibc=f2f11596d60ca5f332dbe1e6c5390dce75388d7e68f46ce22ab5c4e80c150c38
arm64v1win=da0c15cb8589d1a7e06b40f4234ec9cc686a770676d0c5e2403fc3b2fd0c4f36
arm64v1mingw=da0c15cb8589d1a7e06b40f4234ec9cc686a770676d0c5e2403fc3b2fd0c4f36
arm64v1linux=f2f11596d60ca5f332dbe1e6c5390dce75388d7e68f46ce22ab5c4e80c150c38
arm64v1musl=f2f11596d60ca5f332dbe1e6c5390dce75388d7e68f46ce22ab5c4e80c150c38
arm64v1glibc=f2f11596d60ca5f332dbe1e6c5390dce75388d7e68f46ce22ab5c4e80c150c38
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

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
x64mac=e356184da5179338f012a775c5286257b57c20eeb8c98d860f11edf5056b4938
x64win=be00443d2a35397d4f2ad7890e8d54dde8f5cff435f3407b0c4386ef24e357df
x64mingw=be00443d2a35397d4f2ad7890e8d54dde8f5cff435f3407b0c4386ef24e357df
x64freebsd=842a606ee1601b3d5b0e14559ef3d4dcb79cb2c27a17b37c3ab6e9d4cb3a3c31
x64openbsd=ab77067fd73f538ccef1643c4ed2c74c669ddfc4dee89f9b131182e223db98f5
x64netbsd=ec551f427bb8f11c12b46eb025a55f34a76ce08332e996fe861fd237c50aa0ed
x64musl=ec551f427bb8f11c12b46eb025a55f34a76ce08332e996fe861fd237c50aa0ed
x64glibc=ec551f427bb8f11c12b46eb025a55f34a76ce08332e996fe861fd237c50aa0ed
x64linux=ec551f427bb8f11c12b46eb025a55f34a76ce08332e996fe861fd237c50aa0ed
x64elf=ec551f427bb8f11c12b46eb025a55f34a76ce08332e996fe861fd237c50aa0ed
x64v1mac=e356184da5179338f012a775c5286257b57c20eeb8c98d860f11edf5056b4938
x64v1win=be00443d2a35397d4f2ad7890e8d54dde8f5cff435f3407b0c4386ef24e357df
x64v1mingw=be00443d2a35397d4f2ad7890e8d54dde8f5cff435f3407b0c4386ef24e357df
x64v1freebsd=842a606ee1601b3d5b0e14559ef3d4dcb79cb2c27a17b37c3ab6e9d4cb3a3c31
x64v1openbsd=ab77067fd73f538ccef1643c4ed2c74c669ddfc4dee89f9b131182e223db98f5
x64v1netbsd=ec551f427bb8f11c12b46eb025a55f34a76ce08332e996fe861fd237c50aa0ed
x64v1musl=ec551f427bb8f11c12b46eb025a55f34a76ce08332e996fe861fd237c50aa0ed
x64v1glibc=ec551f427bb8f11c12b46eb025a55f34a76ce08332e996fe861fd237c50aa0ed
x64v1linux=ec551f427bb8f11c12b46eb025a55f34a76ce08332e996fe861fd237c50aa0ed
x64v1elf=ec551f427bb8f11c12b46eb025a55f34a76ce08332e996fe861fd237c50aa0ed
arm64mac=2a2bc5bbadb9a137135864c1ed3d3cc4fa8696940e2ee2c737c78e8a3852f85d
arm64win=8aa31c016131452bff36f07d3c6bc14ed3b590e9e428873989f5caad912ea6f9
arm64mingw=8aa31c016131452bff36f07d3c6bc14ed3b590e9e428873989f5caad912ea6f9
arm64linux=48793ea3bbab7af86e3236c372a79aae362b86907efbf2478406854d8b1f9608
arm64musl=48793ea3bbab7af86e3236c372a79aae362b86907efbf2478406854d8b1f9608
arm64glibc=48793ea3bbab7af86e3236c372a79aae362b86907efbf2478406854d8b1f9608
arm64v1win=8aa31c016131452bff36f07d3c6bc14ed3b590e9e428873989f5caad912ea6f9
arm64v1mingw=8aa31c016131452bff36f07d3c6bc14ed3b590e9e428873989f5caad912ea6f9
arm64v1linux=48793ea3bbab7af86e3236c372a79aae362b86907efbf2478406854d8b1f9608
arm64v1musl=48793ea3bbab7af86e3236c372a79aae362b86907efbf2478406854d8b1f9608
arm64v1glibc=48793ea3bbab7af86e3236c372a79aae362b86907efbf2478406854d8b1f9608
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

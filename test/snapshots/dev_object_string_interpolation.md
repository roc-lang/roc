# META
~~~ini
description=String interpolation and concatenation
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

greeting = "Hello"
name = "World"
main = "${greeting}, ${name}!"
~~~
## platform.roc
~~~roc
platform ""
    requires {} { main : Str }
    exposes []
    packages {}
    provides { "roc_main": main_for_host }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

main_for_host : Str
main_for_host = main
~~~
# MONO
~~~roc
# platform
main_for_host = <required>

# app
greeting = "Hello"
name = "World"
main = {
	cinterp_0 = greeting
	cinterp_1 = name
	<interpolation>("", [cinterp_0, ", ", cinterp_1, "!"])
}

~~~
# DEV OUTPUT
~~~ini
x64mac=a2bc0852bab04fddcd73522b0e1ee4503222b85b7be0437e55e1ff1f6b44183b
x64win=1575c4cb38d2aa6d7570c42896cae8c9578ad018d559442bd8da84a85d0561f7
x64mingw=1575c4cb38d2aa6d7570c42896cae8c9578ad018d559442bd8da84a85d0561f7
x64freebsd=78fcfd352f4e6a6eab3f667a8e7565091c1dd9c6229a4665eac0e7a2d718fd96
x64openbsd=f8bf67e023ca2a42d49e77cfd0bbb09d720025e34224d70c75745689f83fcd89
x64netbsd=9d16032966c23536c74eacc10cbf97c73429635c607029e404a5eedd8a58fd67
x64musl=9d16032966c23536c74eacc10cbf97c73429635c607029e404a5eedd8a58fd67
x64glibc=9d16032966c23536c74eacc10cbf97c73429635c607029e404a5eedd8a58fd67
x64linux=9d16032966c23536c74eacc10cbf97c73429635c607029e404a5eedd8a58fd67
x64elf=9d16032966c23536c74eacc10cbf97c73429635c607029e404a5eedd8a58fd67
x64v1mac=a2bc0852bab04fddcd73522b0e1ee4503222b85b7be0437e55e1ff1f6b44183b
x64v1win=1575c4cb38d2aa6d7570c42896cae8c9578ad018d559442bd8da84a85d0561f7
x64v1mingw=1575c4cb38d2aa6d7570c42896cae8c9578ad018d559442bd8da84a85d0561f7
x64v1freebsd=78fcfd352f4e6a6eab3f667a8e7565091c1dd9c6229a4665eac0e7a2d718fd96
x64v1openbsd=f8bf67e023ca2a42d49e77cfd0bbb09d720025e34224d70c75745689f83fcd89
x64v1netbsd=9d16032966c23536c74eacc10cbf97c73429635c607029e404a5eedd8a58fd67
x64v1musl=9d16032966c23536c74eacc10cbf97c73429635c607029e404a5eedd8a58fd67
x64v1glibc=9d16032966c23536c74eacc10cbf97c73429635c607029e404a5eedd8a58fd67
x64v1linux=9d16032966c23536c74eacc10cbf97c73429635c607029e404a5eedd8a58fd67
x64v1elf=9d16032966c23536c74eacc10cbf97c73429635c607029e404a5eedd8a58fd67
arm64mac=a7a1b3f44a5c9a1bb17d8e17de4a3d9187f51186afb1401c7b8650fb2ff374ce
arm64win=ccaa8f0b05520fb92e891e98c15fa2623e8c2e668ccbcf0ecd999b83bcafe83c
arm64mingw=ccaa8f0b05520fb92e891e98c15fa2623e8c2e668ccbcf0ecd999b83bcafe83c
arm64linux=9a6adc2db830b9feed6b8f536ee443787ff547b27d9f137e6fdaadffe67abc12
arm64musl=9a6adc2db830b9feed6b8f536ee443787ff547b27d9f137e6fdaadffe67abc12
arm64glibc=9a6adc2db830b9feed6b8f536ee443787ff547b27d9f137e6fdaadffe67abc12
arm64v1win=ccaa8f0b05520fb92e891e98c15fa2623e8c2e668ccbcf0ecd999b83bcafe83c
arm64v1mingw=ccaa8f0b05520fb92e891e98c15fa2623e8c2e668ccbcf0ecd999b83bcafe83c
arm64v1linux=9a6adc2db830b9feed6b8f536ee443787ff547b27d9f137e6fdaadffe67abc12
arm64v1musl=9a6adc2db830b9feed6b8f536ee443787ff547b27d9f137e6fdaadffe67abc12
arm64v1glibc=9a6adc2db830b9feed6b8f536ee443787ff547b27d9f137e6fdaadffe67abc12
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

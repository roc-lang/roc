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
x64mac=10147da4ecef21ae81dc1d716b33d6db6a348546528361268823ec50c6bb6c2e
x64win=1575c4cb38d2aa6d7570c42896cae8c9578ad018d559442bd8da84a85d0561f7
x64mingw=1575c4cb38d2aa6d7570c42896cae8c9578ad018d559442bd8da84a85d0561f7
x64freebsd=003fe0f55f6d1ef826721022e7c9c99c8097ebf5a8b2e329406144927442259f
x64openbsd=a06c186629d62cbd363f5ca070ce6be73e57deae2f87c471ce278b3a5fd937cb
x64netbsd=eb4afa7ccd8c62b716dd49ea3863874107c642d0edd01ac814ed9757bd7b48b7
x64musl=eb4afa7ccd8c62b716dd49ea3863874107c642d0edd01ac814ed9757bd7b48b7
x64glibc=eb4afa7ccd8c62b716dd49ea3863874107c642d0edd01ac814ed9757bd7b48b7
x64linux=eb4afa7ccd8c62b716dd49ea3863874107c642d0edd01ac814ed9757bd7b48b7
x64elf=eb4afa7ccd8c62b716dd49ea3863874107c642d0edd01ac814ed9757bd7b48b7
x64v1mac=10147da4ecef21ae81dc1d716b33d6db6a348546528361268823ec50c6bb6c2e
x64v1win=1575c4cb38d2aa6d7570c42896cae8c9578ad018d559442bd8da84a85d0561f7
x64v1mingw=1575c4cb38d2aa6d7570c42896cae8c9578ad018d559442bd8da84a85d0561f7
x64v1freebsd=003fe0f55f6d1ef826721022e7c9c99c8097ebf5a8b2e329406144927442259f
x64v1openbsd=a06c186629d62cbd363f5ca070ce6be73e57deae2f87c471ce278b3a5fd937cb
x64v1netbsd=eb4afa7ccd8c62b716dd49ea3863874107c642d0edd01ac814ed9757bd7b48b7
x64v1musl=eb4afa7ccd8c62b716dd49ea3863874107c642d0edd01ac814ed9757bd7b48b7
x64v1glibc=eb4afa7ccd8c62b716dd49ea3863874107c642d0edd01ac814ed9757bd7b48b7
x64v1linux=eb4afa7ccd8c62b716dd49ea3863874107c642d0edd01ac814ed9757bd7b48b7
x64v1elf=eb4afa7ccd8c62b716dd49ea3863874107c642d0edd01ac814ed9757bd7b48b7
arm64mac=734a0de9167aae33c896674f0872d499b0d658674e8b111276c6ea33bf4e79e3
arm64win=ccaa8f0b05520fb92e891e98c15fa2623e8c2e668ccbcf0ecd999b83bcafe83c
arm64mingw=ccaa8f0b05520fb92e891e98c15fa2623e8c2e668ccbcf0ecd999b83bcafe83c
arm64linux=d16fb186920fb1bf79dc6a9f9d4000921d3bac0a7d36eae419bb42ff8a520ec6
arm64musl=d16fb186920fb1bf79dc6a9f9d4000921d3bac0a7d36eae419bb42ff8a520ec6
arm64glibc=d16fb186920fb1bf79dc6a9f9d4000921d3bac0a7d36eae419bb42ff8a520ec6
arm64v1win=ccaa8f0b05520fb92e891e98c15fa2623e8c2e668ccbcf0ecd999b83bcafe83c
arm64v1mingw=ccaa8f0b05520fb92e891e98c15fa2623e8c2e668ccbcf0ecd999b83bcafe83c
arm64v1linux=d16fb186920fb1bf79dc6a9f9d4000921d3bac0a7d36eae419bb42ff8a520ec6
arm64v1musl=d16fb186920fb1bf79dc6a9f9d4000921d3bac0a7d36eae419bb42ff8a520ec6
arm64v1glibc=d16fb186920fb1bf79dc6a9f9d4000921d3bac0a7d36eae419bb42ff8a520ec6
arm32linux=0df45ba5bf208f1826e0ba0dc63e3e448b4883ad8f11ffc7d0560758b2b6c554
arm32musl=0df45ba5bf208f1826e0ba0dc63e3e448b4883ad8f11ffc7d0560758b2b6c554
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

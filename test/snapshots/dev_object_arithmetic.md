# META
~~~ini
description=Integer arithmetic with I64 return type
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

main : I64
main = add(3, 4) * 2

add : I64, I64 -> I64
add = |a, b| a + b
~~~
## platform.roc
~~~roc
platform ""
    requires {} { main : I64 }
    exposes []
    packages {}
    provides { "roc_main": main_for_host }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

main_for_host : I64
main_for_host = main
~~~
# MONO
~~~roc
# platform
main_for_host = <required>

# app
main = add(3, 4) * 2
add = |a, b| a + b

~~~
# DEV OUTPUT
~~~ini
x64mac=169a7ceb31e8a1dbebd9adf080d4abdacd010e0b6270fe39e7c01bbd3da4f400
x64win=798f2c679b2b15ba6f4802ad9c98fd16084bcd96732f208345fe7d11c7956314
x64mingw=798f2c679b2b15ba6f4802ad9c98fd16084bcd96732f208345fe7d11c7956314
x64freebsd=19ccad6f0e2de0668304d58c4eeed065630808e5f888ebd670ac5e28c3252b43
x64openbsd=a3f3d720596edecab5f7d970f418418dac384f7e3ccba1aa9fc559c8d968473e
x64netbsd=49b2edba854c48e903758ffe2385cf7832bca9de72e62cd141d65d3a6bf8fc57
x64musl=49b2edba854c48e903758ffe2385cf7832bca9de72e62cd141d65d3a6bf8fc57
x64glibc=49b2edba854c48e903758ffe2385cf7832bca9de72e62cd141d65d3a6bf8fc57
x64linux=49b2edba854c48e903758ffe2385cf7832bca9de72e62cd141d65d3a6bf8fc57
x64elf=49b2edba854c48e903758ffe2385cf7832bca9de72e62cd141d65d3a6bf8fc57
x64v1mac=169a7ceb31e8a1dbebd9adf080d4abdacd010e0b6270fe39e7c01bbd3da4f400
x64v1win=798f2c679b2b15ba6f4802ad9c98fd16084bcd96732f208345fe7d11c7956314
x64v1mingw=798f2c679b2b15ba6f4802ad9c98fd16084bcd96732f208345fe7d11c7956314
x64v1freebsd=19ccad6f0e2de0668304d58c4eeed065630808e5f888ebd670ac5e28c3252b43
x64v1openbsd=a3f3d720596edecab5f7d970f418418dac384f7e3ccba1aa9fc559c8d968473e
x64v1netbsd=49b2edba854c48e903758ffe2385cf7832bca9de72e62cd141d65d3a6bf8fc57
x64v1musl=49b2edba854c48e903758ffe2385cf7832bca9de72e62cd141d65d3a6bf8fc57
x64v1glibc=49b2edba854c48e903758ffe2385cf7832bca9de72e62cd141d65d3a6bf8fc57
x64v1linux=49b2edba854c48e903758ffe2385cf7832bca9de72e62cd141d65d3a6bf8fc57
x64v1elf=49b2edba854c48e903758ffe2385cf7832bca9de72e62cd141d65d3a6bf8fc57
arm64mac=b573dac57841d28453a0b7ac9e098fd344a118052139c600565b2031a737a5db
arm64win=5e6eb30e6419f7efed5e13f4391aec3839a2781fab96b9783f899fe6ebb1bb11
arm64mingw=5e6eb30e6419f7efed5e13f4391aec3839a2781fab96b9783f899fe6ebb1bb11
arm64linux=d6768f4fe5f6f8aed4f65e52231bcb3e6ba17969ab3e76b8919fa68592e5aa33
arm64musl=d6768f4fe5f6f8aed4f65e52231bcb3e6ba17969ab3e76b8919fa68592e5aa33
arm64glibc=d6768f4fe5f6f8aed4f65e52231bcb3e6ba17969ab3e76b8919fa68592e5aa33
arm64v1win=5e6eb30e6419f7efed5e13f4391aec3839a2781fab96b9783f899fe6ebb1bb11
arm64v1mingw=5e6eb30e6419f7efed5e13f4391aec3839a2781fab96b9783f899fe6ebb1bb11
arm64v1linux=d6768f4fe5f6f8aed4f65e52231bcb3e6ba17969ab3e76b8919fa68592e5aa33
arm64v1musl=d6768f4fe5f6f8aed4f65e52231bcb3e6ba17969ab3e76b8919fa68592e5aa33
arm64v1glibc=d6768f4fe5f6f8aed4f65e52231bcb3e6ba17969ab3e76b8919fa68592e5aa33
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

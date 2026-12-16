# META
~~~ini
description=Tag unions and pattern matching
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

Color : [Red, Green, Blue]

to_str : Color -> Str
to_str = |color|
    match color {
        Red => "red"
        Green => "green"
        Blue => "blue"
    }

main = to_str(Red)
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
to_str = |color| match color {
	Red => "red"
	Green => "green"
	Blue => "blue"
}
main = to_str(Red)

~~~
# DEV OUTPUT
~~~ini
x64mac=41121d3285a0b14f1d2018bd067584cc551a87fdb8a85ace3d06e9931910dfb6
x64win=665a3ded04bd6402077a4fec2f38b94f916d94f3c303122d506dde40219a6422
x64mingw=665a3ded04bd6402077a4fec2f38b94f916d94f3c303122d506dde40219a6422
x64freebsd=bfd0305ea473b7ba5a44089446e71a651cb433587a99f2ea4c1b49b4c718f46a
x64openbsd=9df9b7ff4395a74ed231d43e77dcec022fca3b94e9ca1886b34fe1412de3695e
x64netbsd=0e799c8863e0aefeba1be65ab37d62e828710f27bd72f309a26bc5abd44da345
x64musl=0e799c8863e0aefeba1be65ab37d62e828710f27bd72f309a26bc5abd44da345
x64glibc=0e799c8863e0aefeba1be65ab37d62e828710f27bd72f309a26bc5abd44da345
x64linux=0e799c8863e0aefeba1be65ab37d62e828710f27bd72f309a26bc5abd44da345
x64elf=0e799c8863e0aefeba1be65ab37d62e828710f27bd72f309a26bc5abd44da345
x64v1mac=41121d3285a0b14f1d2018bd067584cc551a87fdb8a85ace3d06e9931910dfb6
x64v1win=665a3ded04bd6402077a4fec2f38b94f916d94f3c303122d506dde40219a6422
x64v1mingw=665a3ded04bd6402077a4fec2f38b94f916d94f3c303122d506dde40219a6422
x64v1freebsd=bfd0305ea473b7ba5a44089446e71a651cb433587a99f2ea4c1b49b4c718f46a
x64v1openbsd=9df9b7ff4395a74ed231d43e77dcec022fca3b94e9ca1886b34fe1412de3695e
x64v1netbsd=0e799c8863e0aefeba1be65ab37d62e828710f27bd72f309a26bc5abd44da345
x64v1musl=0e799c8863e0aefeba1be65ab37d62e828710f27bd72f309a26bc5abd44da345
x64v1glibc=0e799c8863e0aefeba1be65ab37d62e828710f27bd72f309a26bc5abd44da345
x64v1linux=0e799c8863e0aefeba1be65ab37d62e828710f27bd72f309a26bc5abd44da345
x64v1elf=0e799c8863e0aefeba1be65ab37d62e828710f27bd72f309a26bc5abd44da345
arm64mac=34c58463743140feb323b3534ca6d01655386184c06bea37c829cb33f9c7c48e
arm64win=fa027ec89dbc676c2c140b0b41de0080a5cf79d25cde4f79cedb458687e5a3e3
arm64mingw=fa027ec89dbc676c2c140b0b41de0080a5cf79d25cde4f79cedb458687e5a3e3
arm64linux=971fa701931157b20716230e5c255c5566fe9b64fb51da52b6c1146f1f583aa0
arm64musl=971fa701931157b20716230e5c255c5566fe9b64fb51da52b6c1146f1f583aa0
arm64glibc=971fa701931157b20716230e5c255c5566fe9b64fb51da52b6c1146f1f583aa0
arm64v1win=fa027ec89dbc676c2c140b0b41de0080a5cf79d25cde4f79cedb458687e5a3e3
arm64v1mingw=fa027ec89dbc676c2c140b0b41de0080a5cf79d25cde4f79cedb458687e5a3e3
arm64v1linux=971fa701931157b20716230e5c255c5566fe9b64fb51da52b6c1146f1f583aa0
arm64v1musl=971fa701931157b20716230e5c255c5566fe9b64fb51da52b6c1146f1f583aa0
arm64v1glibc=971fa701931157b20716230e5c255c5566fe9b64fb51da52b6c1146f1f583aa0
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

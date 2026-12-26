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
x64freebsd=6c3841522f3ebb723f0988e60a4099bc02369b575dd603746224f0bb2ef670f9
x64openbsd=725a07558cae47111bfb3c4b5d81637569cfd4a769b95aa909f164ef7a4f1bfd
x64netbsd=7a9582b33acc63c0ec04c905b2d218edc9540b50b3fc7ac0e3d709278e07ab0e
x64musl=7a9582b33acc63c0ec04c905b2d218edc9540b50b3fc7ac0e3d709278e07ab0e
x64glibc=7a9582b33acc63c0ec04c905b2d218edc9540b50b3fc7ac0e3d709278e07ab0e
x64linux=7a9582b33acc63c0ec04c905b2d218edc9540b50b3fc7ac0e3d709278e07ab0e
x64elf=7a9582b33acc63c0ec04c905b2d218edc9540b50b3fc7ac0e3d709278e07ab0e
x64v1mac=41121d3285a0b14f1d2018bd067584cc551a87fdb8a85ace3d06e9931910dfb6
x64v1win=665a3ded04bd6402077a4fec2f38b94f916d94f3c303122d506dde40219a6422
x64v1mingw=665a3ded04bd6402077a4fec2f38b94f916d94f3c303122d506dde40219a6422
x64v1freebsd=6c3841522f3ebb723f0988e60a4099bc02369b575dd603746224f0bb2ef670f9
x64v1openbsd=725a07558cae47111bfb3c4b5d81637569cfd4a769b95aa909f164ef7a4f1bfd
x64v1netbsd=7a9582b33acc63c0ec04c905b2d218edc9540b50b3fc7ac0e3d709278e07ab0e
x64v1musl=7a9582b33acc63c0ec04c905b2d218edc9540b50b3fc7ac0e3d709278e07ab0e
x64v1glibc=7a9582b33acc63c0ec04c905b2d218edc9540b50b3fc7ac0e3d709278e07ab0e
x64v1linux=7a9582b33acc63c0ec04c905b2d218edc9540b50b3fc7ac0e3d709278e07ab0e
x64v1elf=7a9582b33acc63c0ec04c905b2d218edc9540b50b3fc7ac0e3d709278e07ab0e
arm64mac=34c58463743140feb323b3534ca6d01655386184c06bea37c829cb33f9c7c48e
arm64win=fa027ec89dbc676c2c140b0b41de0080a5cf79d25cde4f79cedb458687e5a3e3
arm64mingw=fa027ec89dbc676c2c140b0b41de0080a5cf79d25cde4f79cedb458687e5a3e3
arm64linux=65e4363f68922e08dbbf011cf46e1a7bfde33abc7607c66a0873401dc436e4c5
arm64musl=65e4363f68922e08dbbf011cf46e1a7bfde33abc7607c66a0873401dc436e4c5
arm64glibc=65e4363f68922e08dbbf011cf46e1a7bfde33abc7607c66a0873401dc436e4c5
arm64v1win=fa027ec89dbc676c2c140b0b41de0080a5cf79d25cde4f79cedb458687e5a3e3
arm64v1mingw=fa027ec89dbc676c2c140b0b41de0080a5cf79d25cde4f79cedb458687e5a3e3
arm64v1linux=65e4363f68922e08dbbf011cf46e1a7bfde33abc7607c66a0873401dc436e4c5
arm64v1musl=65e4363f68922e08dbbf011cf46e1a7bfde33abc7607c66a0873401dc436e4c5
arm64v1glibc=65e4363f68922e08dbbf011cf46e1a7bfde33abc7607c66a0873401dc436e4c5
arm32linux=935bceff721bc3e95b312cca99bb0f9bcd1b0df5f9e97e9bfcd816c8092acb25
arm32musl=935bceff721bc3e95b312cca99bb0f9bcd1b0df5f9e97e9bfcd816c8092acb25
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

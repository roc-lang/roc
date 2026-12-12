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
x64mac=d8f328395686b0b47942ce77441f468c13afd5c543d656381588c82bef6e3387
x64win=665a3ded04bd6402077a4fec2f38b94f916d94f3c303122d506dde40219a6422
x64mingw=665a3ded04bd6402077a4fec2f38b94f916d94f3c303122d506dde40219a6422
x64freebsd=3713ecb06094d97eda21295b8eb834336975ff45e892453394c3ad33478e74ec
x64openbsd=88ccdd31f56bcc8f6b70fb8a84944b53ae662d94253d72289803811e1fcf4777
x64netbsd=8b70db4c232e6cee7167492d84b714f722c46cd22919e8969a08441fcaa503d2
x64musl=8b70db4c232e6cee7167492d84b714f722c46cd22919e8969a08441fcaa503d2
x64glibc=8b70db4c232e6cee7167492d84b714f722c46cd22919e8969a08441fcaa503d2
x64linux=8b70db4c232e6cee7167492d84b714f722c46cd22919e8969a08441fcaa503d2
x64elf=8b70db4c232e6cee7167492d84b714f722c46cd22919e8969a08441fcaa503d2
x64v1mac=d8f328395686b0b47942ce77441f468c13afd5c543d656381588c82bef6e3387
x64v1win=665a3ded04bd6402077a4fec2f38b94f916d94f3c303122d506dde40219a6422
x64v1mingw=665a3ded04bd6402077a4fec2f38b94f916d94f3c303122d506dde40219a6422
x64v1freebsd=3713ecb06094d97eda21295b8eb834336975ff45e892453394c3ad33478e74ec
x64v1openbsd=88ccdd31f56bcc8f6b70fb8a84944b53ae662d94253d72289803811e1fcf4777
x64v1netbsd=8b70db4c232e6cee7167492d84b714f722c46cd22919e8969a08441fcaa503d2
x64v1musl=8b70db4c232e6cee7167492d84b714f722c46cd22919e8969a08441fcaa503d2
x64v1glibc=8b70db4c232e6cee7167492d84b714f722c46cd22919e8969a08441fcaa503d2
x64v1linux=8b70db4c232e6cee7167492d84b714f722c46cd22919e8969a08441fcaa503d2
x64v1elf=8b70db4c232e6cee7167492d84b714f722c46cd22919e8969a08441fcaa503d2
arm64mac=c2fd40659cd87870c0fade2847ac2de13ce250ec2ebf64261f71d62091ed55f5
arm64win=fa027ec89dbc676c2c140b0b41de0080a5cf79d25cde4f79cedb458687e5a3e3
arm64mingw=fa027ec89dbc676c2c140b0b41de0080a5cf79d25cde4f79cedb458687e5a3e3
arm64linux=2bc5383d736300ce618bc48e0b390ad6d25e25acea573640bbd94947140a5e6b
arm64musl=2bc5383d736300ce618bc48e0b390ad6d25e25acea573640bbd94947140a5e6b
arm64glibc=2bc5383d736300ce618bc48e0b390ad6d25e25acea573640bbd94947140a5e6b
arm64v1win=fa027ec89dbc676c2c140b0b41de0080a5cf79d25cde4f79cedb458687e5a3e3
arm64v1mingw=fa027ec89dbc676c2c140b0b41de0080a5cf79d25cde4f79cedb458687e5a3e3
arm64v1linux=2bc5383d736300ce618bc48e0b390ad6d25e25acea573640bbd94947140a5e6b
arm64v1musl=2bc5383d736300ce618bc48e0b390ad6d25e25acea573640bbd94947140a5e6b
arm64v1glibc=2bc5383d736300ce618bc48e0b390ad6d25e25acea573640bbd94947140a5e6b
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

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
x64mac=f558e84e8a2885f29a0d65b8de889c0a9e51ff2f7f7a925f6bea306f231dc9c5
x64win=2e2faf56389ed0f60536f7a769375084a6be4a6c34e6f4ad65b058d09b554180
x64mingw=2e2faf56389ed0f60536f7a769375084a6be4a6c34e6f4ad65b058d09b554180
x64freebsd=d841ddc3e7b950d27bd1d0a3d2df5afc7cc5417fb0aa497c25bb5599ec7be1f1
x64openbsd=3d7d1f724bb796024880a19a2a9a7ff47327921af0cb9924929fa2d19cc10015
x64netbsd=4c3a9520bb2fbdc709fd74a73e3c9e3ad4ce3fb84a3f79e94a2aaa18e8a80945
x64musl=4c3a9520bb2fbdc709fd74a73e3c9e3ad4ce3fb84a3f79e94a2aaa18e8a80945
x64glibc=4c3a9520bb2fbdc709fd74a73e3c9e3ad4ce3fb84a3f79e94a2aaa18e8a80945
x64linux=4c3a9520bb2fbdc709fd74a73e3c9e3ad4ce3fb84a3f79e94a2aaa18e8a80945
x64elf=4c3a9520bb2fbdc709fd74a73e3c9e3ad4ce3fb84a3f79e94a2aaa18e8a80945
x64v1mac=f558e84e8a2885f29a0d65b8de889c0a9e51ff2f7f7a925f6bea306f231dc9c5
x64v1win=2e2faf56389ed0f60536f7a769375084a6be4a6c34e6f4ad65b058d09b554180
x64v1mingw=2e2faf56389ed0f60536f7a769375084a6be4a6c34e6f4ad65b058d09b554180
x64v1freebsd=d841ddc3e7b950d27bd1d0a3d2df5afc7cc5417fb0aa497c25bb5599ec7be1f1
x64v1openbsd=3d7d1f724bb796024880a19a2a9a7ff47327921af0cb9924929fa2d19cc10015
x64v1netbsd=4c3a9520bb2fbdc709fd74a73e3c9e3ad4ce3fb84a3f79e94a2aaa18e8a80945
x64v1musl=4c3a9520bb2fbdc709fd74a73e3c9e3ad4ce3fb84a3f79e94a2aaa18e8a80945
x64v1glibc=4c3a9520bb2fbdc709fd74a73e3c9e3ad4ce3fb84a3f79e94a2aaa18e8a80945
x64v1linux=4c3a9520bb2fbdc709fd74a73e3c9e3ad4ce3fb84a3f79e94a2aaa18e8a80945
x64v1elf=4c3a9520bb2fbdc709fd74a73e3c9e3ad4ce3fb84a3f79e94a2aaa18e8a80945
arm64mac=201b3aadb956eed4ca605444edb70ef3dbf4544ba55c0c4db14b21010d38165f
arm64win=7bdd4648adabbbf9d9800cff1ee33dca56c82a8ec97eb302234285e9b3b718c8
arm64mingw=7bdd4648adabbbf9d9800cff1ee33dca56c82a8ec97eb302234285e9b3b718c8
arm64linux=ad21fdec4f7f39daf2dcf29adfb2cc3c139e3ab5afb6bd93db6f63ab90abb9cf
arm64musl=ad21fdec4f7f39daf2dcf29adfb2cc3c139e3ab5afb6bd93db6f63ab90abb9cf
arm64glibc=ad21fdec4f7f39daf2dcf29adfb2cc3c139e3ab5afb6bd93db6f63ab90abb9cf
arm64v1win=7bdd4648adabbbf9d9800cff1ee33dca56c82a8ec97eb302234285e9b3b718c8
arm64v1mingw=7bdd4648adabbbf9d9800cff1ee33dca56c82a8ec97eb302234285e9b3b718c8
arm64v1linux=ad21fdec4f7f39daf2dcf29adfb2cc3c139e3ab5afb6bd93db6f63ab90abb9cf
arm64v1musl=ad21fdec4f7f39daf2dcf29adfb2cc3c139e3ab5afb6bd93db6f63ab90abb9cf
arm64v1glibc=ad21fdec4f7f39daf2dcf29adfb2cc3c139e3ab5afb6bd93db6f63ab90abb9cf
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

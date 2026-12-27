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
x64mac=210abdbb202b125f3ff678dfd1ac41b85fcea50320ff1c010fbced90f3ff6f53
x64win=b146b852790152422385e1a181164e6e5aa42012f3bbfaf77708ffcaad18d461
x64mingw=b146b852790152422385e1a181164e6e5aa42012f3bbfaf77708ffcaad18d461
x64freebsd=97d42bf4a08fa60946cc5e4a42080ffbd35f9e7a3b50decb963013533225a36f
x64openbsd=714781493f89f2835ef03d7fea37d701b505c29eb19ae0b9bd356c2342c11f1b
x64netbsd=339e5499262008fc39dcfde569f3d6d2b6ac4a5e3c3b95abb7ed82738094c5ba
x64musl=339e5499262008fc39dcfde569f3d6d2b6ac4a5e3c3b95abb7ed82738094c5ba
x64glibc=339e5499262008fc39dcfde569f3d6d2b6ac4a5e3c3b95abb7ed82738094c5ba
x64linux=339e5499262008fc39dcfde569f3d6d2b6ac4a5e3c3b95abb7ed82738094c5ba
x64elf=339e5499262008fc39dcfde569f3d6d2b6ac4a5e3c3b95abb7ed82738094c5ba
x64v1mac=210abdbb202b125f3ff678dfd1ac41b85fcea50320ff1c010fbced90f3ff6f53
x64v1win=b146b852790152422385e1a181164e6e5aa42012f3bbfaf77708ffcaad18d461
x64v1mingw=b146b852790152422385e1a181164e6e5aa42012f3bbfaf77708ffcaad18d461
x64v1freebsd=97d42bf4a08fa60946cc5e4a42080ffbd35f9e7a3b50decb963013533225a36f
x64v1openbsd=714781493f89f2835ef03d7fea37d701b505c29eb19ae0b9bd356c2342c11f1b
x64v1netbsd=339e5499262008fc39dcfde569f3d6d2b6ac4a5e3c3b95abb7ed82738094c5ba
x64v1musl=339e5499262008fc39dcfde569f3d6d2b6ac4a5e3c3b95abb7ed82738094c5ba
x64v1glibc=339e5499262008fc39dcfde569f3d6d2b6ac4a5e3c3b95abb7ed82738094c5ba
x64v1linux=339e5499262008fc39dcfde569f3d6d2b6ac4a5e3c3b95abb7ed82738094c5ba
x64v1elf=339e5499262008fc39dcfde569f3d6d2b6ac4a5e3c3b95abb7ed82738094c5ba
arm64mac=ed751dcddf3818525c6d7b1f3e384c44b8ae44a1712dae94ea6d803ecd264f60
arm64win=b8bb21ce3ea8ba14ae074eb3e868fa4575b31ae57423c7e936bc9f105d749287
arm64mingw=b8bb21ce3ea8ba14ae074eb3e868fa4575b31ae57423c7e936bc9f105d749287
arm64linux=e39d3dd68682fe0e061a37eb8359ae4738d9aae8a3ad9432ae639898e9ee80ce
arm64musl=e39d3dd68682fe0e061a37eb8359ae4738d9aae8a3ad9432ae639898e9ee80ce
arm64glibc=e39d3dd68682fe0e061a37eb8359ae4738d9aae8a3ad9432ae639898e9ee80ce
arm64v1win=b8bb21ce3ea8ba14ae074eb3e868fa4575b31ae57423c7e936bc9f105d749287
arm64v1mingw=b8bb21ce3ea8ba14ae074eb3e868fa4575b31ae57423c7e936bc9f105d749287
arm64v1linux=e39d3dd68682fe0e061a37eb8359ae4738d9aae8a3ad9432ae639898e9ee80ce
arm64v1musl=e39d3dd68682fe0e061a37eb8359ae4738d9aae8a3ad9432ae639898e9ee80ce
arm64v1glibc=e39d3dd68682fe0e061a37eb8359ae4738d9aae8a3ad9432ae639898e9ee80ce
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

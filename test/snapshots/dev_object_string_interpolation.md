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
x64mac=a3fc8963ec1b4ca37a095da460e5bac4646b1601f75b33781dcf8b3e5e4c1767
x64win=d74debbe4fe80a28a8ad5c48f50e201e1a9748583a7d449286ec940588247f46
x64mingw=d74debbe4fe80a28a8ad5c48f50e201e1a9748583a7d449286ec940588247f46
x64freebsd=4d1aa888a907c22b175b2f0a997ec123551ff660966d887bece16c0a36c76390
x64openbsd=4f76834ffba5ed85e7e21f67483564f55466737155b75f2c7a20c373608ff3ba
x64netbsd=197abdb8193559dbb5ce9800406506afb198d1fd3aad58150e79288b9cdc8127
x64musl=197abdb8193559dbb5ce9800406506afb198d1fd3aad58150e79288b9cdc8127
x64glibc=197abdb8193559dbb5ce9800406506afb198d1fd3aad58150e79288b9cdc8127
x64linux=197abdb8193559dbb5ce9800406506afb198d1fd3aad58150e79288b9cdc8127
x64elf=197abdb8193559dbb5ce9800406506afb198d1fd3aad58150e79288b9cdc8127
x64v1mac=a3fc8963ec1b4ca37a095da460e5bac4646b1601f75b33781dcf8b3e5e4c1767
x64v1win=d74debbe4fe80a28a8ad5c48f50e201e1a9748583a7d449286ec940588247f46
x64v1mingw=d74debbe4fe80a28a8ad5c48f50e201e1a9748583a7d449286ec940588247f46
x64v1freebsd=4d1aa888a907c22b175b2f0a997ec123551ff660966d887bece16c0a36c76390
x64v1openbsd=4f76834ffba5ed85e7e21f67483564f55466737155b75f2c7a20c373608ff3ba
x64v1netbsd=197abdb8193559dbb5ce9800406506afb198d1fd3aad58150e79288b9cdc8127
x64v1musl=197abdb8193559dbb5ce9800406506afb198d1fd3aad58150e79288b9cdc8127
x64v1glibc=197abdb8193559dbb5ce9800406506afb198d1fd3aad58150e79288b9cdc8127
x64v1linux=197abdb8193559dbb5ce9800406506afb198d1fd3aad58150e79288b9cdc8127
x64v1elf=197abdb8193559dbb5ce9800406506afb198d1fd3aad58150e79288b9cdc8127
arm64mac=f6ccb780b5c2d40e22d52018477413ac9fc2d451e213745fb8f58c7758562a4e
arm64win=a19b2a0387b2b131a2c93a1a2da5a57d6e83d4621b5a520dd5bbb2252a81a9a7
arm64mingw=a19b2a0387b2b131a2c93a1a2da5a57d6e83d4621b5a520dd5bbb2252a81a9a7
arm64linux=2c353506d1ba304ca604deec0f43fb9629cbdd77b43cb5574bc04558e32be8c2
arm64musl=2c353506d1ba304ca604deec0f43fb9629cbdd77b43cb5574bc04558e32be8c2
arm64glibc=2c353506d1ba304ca604deec0f43fb9629cbdd77b43cb5574bc04558e32be8c2
arm64v1win=a19b2a0387b2b131a2c93a1a2da5a57d6e83d4621b5a520dd5bbb2252a81a9a7
arm64v1mingw=a19b2a0387b2b131a2c93a1a2da5a57d6e83d4621b5a520dd5bbb2252a81a9a7
arm64v1linux=2c353506d1ba304ca604deec0f43fb9629cbdd77b43cb5574bc04558e32be8c2
arm64v1musl=2c353506d1ba304ca604deec0f43fb9629cbdd77b43cb5574bc04558e32be8c2
arm64v1glibc=2c353506d1ba304ca604deec0f43fb9629cbdd77b43cb5574bc04558e32be8c2
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

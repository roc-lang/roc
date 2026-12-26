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
x64mac=7ec0a60b0e80e84dd524264bc6131d722c4ad11bbddf7c749c3ead210ecff163
x64win=8ea27888a426699a1a5633532fdc928e4d7edb2e7fbb3d3ea309df9ccfaea963
x64mingw=8ea27888a426699a1a5633532fdc928e4d7edb2e7fbb3d3ea309df9ccfaea963
x64freebsd=9151e05222aef6a738099b8dab7d02c4aefe342dbe3e64feff690070eaf52e79
x64openbsd=73d898ad938c5a321157a4112ea05fccab637693961a79b2624cbae7ad59126b
x64netbsd=bbf7b75484c54f40269cb20648f03e636d74d739c68326c1febe6276a013b234
x64musl=bbf7b75484c54f40269cb20648f03e636d74d739c68326c1febe6276a013b234
x64glibc=bbf7b75484c54f40269cb20648f03e636d74d739c68326c1febe6276a013b234
x64linux=bbf7b75484c54f40269cb20648f03e636d74d739c68326c1febe6276a013b234
x64elf=bbf7b75484c54f40269cb20648f03e636d74d739c68326c1febe6276a013b234
x64v1mac=7ec0a60b0e80e84dd524264bc6131d722c4ad11bbddf7c749c3ead210ecff163
x64v1win=8ea27888a426699a1a5633532fdc928e4d7edb2e7fbb3d3ea309df9ccfaea963
x64v1mingw=8ea27888a426699a1a5633532fdc928e4d7edb2e7fbb3d3ea309df9ccfaea963
x64v1freebsd=9151e05222aef6a738099b8dab7d02c4aefe342dbe3e64feff690070eaf52e79
x64v1openbsd=73d898ad938c5a321157a4112ea05fccab637693961a79b2624cbae7ad59126b
x64v1netbsd=bbf7b75484c54f40269cb20648f03e636d74d739c68326c1febe6276a013b234
x64v1musl=bbf7b75484c54f40269cb20648f03e636d74d739c68326c1febe6276a013b234
x64v1glibc=bbf7b75484c54f40269cb20648f03e636d74d739c68326c1febe6276a013b234
x64v1linux=bbf7b75484c54f40269cb20648f03e636d74d739c68326c1febe6276a013b234
x64v1elf=bbf7b75484c54f40269cb20648f03e636d74d739c68326c1febe6276a013b234
arm64mac=2e8e84638a505269bcca26e7eeff05c39eb987060e739fc1d81f559fbf20a265
arm64win=f3143026d08be5c6e6797650d85b9aadf58bd88dc87a5fae452f9ae894398c31
arm64mingw=f3143026d08be5c6e6797650d85b9aadf58bd88dc87a5fae452f9ae894398c31
arm64linux=e09a29bb9e56dc99f32a8a6b621c6bf74dc3745e029c1e42ddf9ccd4c04cbb16
arm64musl=e09a29bb9e56dc99f32a8a6b621c6bf74dc3745e029c1e42ddf9ccd4c04cbb16
arm64glibc=e09a29bb9e56dc99f32a8a6b621c6bf74dc3745e029c1e42ddf9ccd4c04cbb16
arm64v1win=f3143026d08be5c6e6797650d85b9aadf58bd88dc87a5fae452f9ae894398c31
arm64v1mingw=f3143026d08be5c6e6797650d85b9aadf58bd88dc87a5fae452f9ae894398c31
arm64v1linux=e09a29bb9e56dc99f32a8a6b621c6bf74dc3745e029c1e42ddf9ccd4c04cbb16
arm64v1musl=e09a29bb9e56dc99f32a8a6b621c6bf74dc3745e029c1e42ddf9ccd4c04cbb16
arm64v1glibc=e09a29bb9e56dc99f32a8a6b621c6bf74dc3745e029c1e42ddf9ccd4c04cbb16
arm32linux=d37221ecef732b02db92bc45787698377797efa75cf4db217831105aa3297f7e
arm32musl=d37221ecef732b02db92bc45787698377797efa75cf4db217831105aa3297f7e
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

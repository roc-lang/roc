# META
~~~ini
description=Nested tag matching through as-pattern wrapper
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

Error : [Exit(I64), NotFound]
Result : [Ok(I64), Err(Error)]

extract_code : Result -> I64
extract_code = |result|
    match result {
        Ok(n) => n
        Err(Exit(code) as inner) =>
            match inner {
                Exit(_) => code
                _ => -2
            }
        Err(_) => -1
    }

main = Str.inspect(extract_code(Err(Exit(42))))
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
extract_code = |result| match result {
	Ok(n) => n
	Err(Exit(code) as inner) => match Exit(code) as inner {
		Exit(_) => code
		_ => -2
	}
	Err(_) => -1
}
main = inspect(extract_code(Err(Exit(42))))

~~~
# DEV OUTPUT
~~~ini
x64mac=53fc533331470ad5285dc14138194ffe5acc011f5799e7d4a71a629844bd2392
x64win=463b0bf98b73dcca4258152d38c061ddbac1432b7c1655f570bc8b1edec27f81
x64mingw=463b0bf98b73dcca4258152d38c061ddbac1432b7c1655f570bc8b1edec27f81
x64freebsd=949f7fe297fc4ef155a9d8708ab278e756ea0a930308d81076d5f11ed931c99a
x64openbsd=08d94470cc1f5b7c9ee08d8204da9c5ba96056cedd987f27ac99aae2d524bc5a
x64netbsd=67b55ecf0cb9b634c5f28371fdf393d0e0196dc95194a18a1e84690ea457b186
x64musl=67b55ecf0cb9b634c5f28371fdf393d0e0196dc95194a18a1e84690ea457b186
x64glibc=67b55ecf0cb9b634c5f28371fdf393d0e0196dc95194a18a1e84690ea457b186
x64linux=67b55ecf0cb9b634c5f28371fdf393d0e0196dc95194a18a1e84690ea457b186
x64elf=67b55ecf0cb9b634c5f28371fdf393d0e0196dc95194a18a1e84690ea457b186
x64v1mac=53fc533331470ad5285dc14138194ffe5acc011f5799e7d4a71a629844bd2392
x64v1win=463b0bf98b73dcca4258152d38c061ddbac1432b7c1655f570bc8b1edec27f81
x64v1mingw=463b0bf98b73dcca4258152d38c061ddbac1432b7c1655f570bc8b1edec27f81
x64v1freebsd=949f7fe297fc4ef155a9d8708ab278e756ea0a930308d81076d5f11ed931c99a
x64v1openbsd=08d94470cc1f5b7c9ee08d8204da9c5ba96056cedd987f27ac99aae2d524bc5a
x64v1netbsd=67b55ecf0cb9b634c5f28371fdf393d0e0196dc95194a18a1e84690ea457b186
x64v1musl=67b55ecf0cb9b634c5f28371fdf393d0e0196dc95194a18a1e84690ea457b186
x64v1glibc=67b55ecf0cb9b634c5f28371fdf393d0e0196dc95194a18a1e84690ea457b186
x64v1linux=67b55ecf0cb9b634c5f28371fdf393d0e0196dc95194a18a1e84690ea457b186
x64v1elf=67b55ecf0cb9b634c5f28371fdf393d0e0196dc95194a18a1e84690ea457b186
arm64mac=a9cb683fea8829136d1424a6bfaeb07de2bae6c5cafae2ed54e6580e919c6c50
arm64win=0cc16e29eb9420d931cee0cfec8167b05848474d5b1f79db4e0dbedeb0ee3bb6
arm64mingw=0cc16e29eb9420d931cee0cfec8167b05848474d5b1f79db4e0dbedeb0ee3bb6
arm64linux=0091e9797710d048d4facbfa9408ebb869eebd9764ec7cce4cf509a9764541f9
arm64musl=0091e9797710d048d4facbfa9408ebb869eebd9764ec7cce4cf509a9764541f9
arm64glibc=0091e9797710d048d4facbfa9408ebb869eebd9764ec7cce4cf509a9764541f9
arm64v1win=0cc16e29eb9420d931cee0cfec8167b05848474d5b1f79db4e0dbedeb0ee3bb6
arm64v1mingw=0cc16e29eb9420d931cee0cfec8167b05848474d5b1f79db4e0dbedeb0ee3bb6
arm64v1linux=0091e9797710d048d4facbfa9408ebb869eebd9764ec7cce4cf509a9764541f9
arm64v1musl=0091e9797710d048d4facbfa9408ebb869eebd9764ec7cce4cf509a9764541f9
arm64v1glibc=0091e9797710d048d4facbfa9408ebb869eebd9764ec7cce4cf509a9764541f9
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

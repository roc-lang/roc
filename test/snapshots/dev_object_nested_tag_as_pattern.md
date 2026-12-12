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
x64mac=57a61a827dd7f7627de9242e2bbff45af90bf3b83e5c8ca8e222570c5c76d70b
x64win=463b0bf98b73dcca4258152d38c061ddbac1432b7c1655f570bc8b1edec27f81
x64mingw=463b0bf98b73dcca4258152d38c061ddbac1432b7c1655f570bc8b1edec27f81
x64freebsd=83090ce649d94588bc9940c0d41c6080c8a177e37b6f6cd4578e55ebf02119c0
x64openbsd=66588320bba66e5cd73611702e02466b335fffb7780d5879aaf151ebee6222ba
x64netbsd=f1b1a26580c209eaa71e9fce9c5e9a73a5b786bbb155c8ec65de6e94568f90ab
x64musl=f1b1a26580c209eaa71e9fce9c5e9a73a5b786bbb155c8ec65de6e94568f90ab
x64glibc=f1b1a26580c209eaa71e9fce9c5e9a73a5b786bbb155c8ec65de6e94568f90ab
x64linux=f1b1a26580c209eaa71e9fce9c5e9a73a5b786bbb155c8ec65de6e94568f90ab
x64elf=f1b1a26580c209eaa71e9fce9c5e9a73a5b786bbb155c8ec65de6e94568f90ab
x64v1mac=57a61a827dd7f7627de9242e2bbff45af90bf3b83e5c8ca8e222570c5c76d70b
x64v1win=463b0bf98b73dcca4258152d38c061ddbac1432b7c1655f570bc8b1edec27f81
x64v1mingw=463b0bf98b73dcca4258152d38c061ddbac1432b7c1655f570bc8b1edec27f81
x64v1freebsd=83090ce649d94588bc9940c0d41c6080c8a177e37b6f6cd4578e55ebf02119c0
x64v1openbsd=66588320bba66e5cd73611702e02466b335fffb7780d5879aaf151ebee6222ba
x64v1netbsd=f1b1a26580c209eaa71e9fce9c5e9a73a5b786bbb155c8ec65de6e94568f90ab
x64v1musl=f1b1a26580c209eaa71e9fce9c5e9a73a5b786bbb155c8ec65de6e94568f90ab
x64v1glibc=f1b1a26580c209eaa71e9fce9c5e9a73a5b786bbb155c8ec65de6e94568f90ab
x64v1linux=f1b1a26580c209eaa71e9fce9c5e9a73a5b786bbb155c8ec65de6e94568f90ab
x64v1elf=f1b1a26580c209eaa71e9fce9c5e9a73a5b786bbb155c8ec65de6e94568f90ab
arm64mac=20343a5a79833cf997d389827ddc060e6c218ad2965765a47b4c33d1c6b09e4a
arm64win=0cc16e29eb9420d931cee0cfec8167b05848474d5b1f79db4e0dbedeb0ee3bb6
arm64mingw=0cc16e29eb9420d931cee0cfec8167b05848474d5b1f79db4e0dbedeb0ee3bb6
arm64linux=57fec785ca3c993a418ccb8b3aa2ae28bebb24e247ab63c94383b52a29c1be42
arm64musl=57fec785ca3c993a418ccb8b3aa2ae28bebb24e247ab63c94383b52a29c1be42
arm64glibc=57fec785ca3c993a418ccb8b3aa2ae28bebb24e247ab63c94383b52a29c1be42
arm64v1win=0cc16e29eb9420d931cee0cfec8167b05848474d5b1f79db4e0dbedeb0ee3bb6
arm64v1mingw=0cc16e29eb9420d931cee0cfec8167b05848474d5b1f79db4e0dbedeb0ee3bb6
arm64v1linux=57fec785ca3c993a418ccb8b3aa2ae28bebb24e247ab63c94383b52a29c1be42
arm64v1musl=57fec785ca3c993a418ccb8b3aa2ae28bebb24e247ab63c94383b52a29c1be42
arm64v1glibc=57fec785ca3c993a418ccb8b3aa2ae28bebb24e247ab63c94383b52a29c1be42
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

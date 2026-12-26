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
x64mac=41c0d1fecd561efdcbf2a04ec897ee9eb2d83c1de1dfb729e55e45aeea072761
x64win=ddbf174a4a7f9579ce67822a1069d2bc24c7520756d3a1782796fc9f2849d387
x64mingw=ddbf174a4a7f9579ce67822a1069d2bc24c7520756d3a1782796fc9f2849d387
x64freebsd=76c77070d9e948862ec90d5d351521ab645971496ea076c49aa6aec43fd765a1
x64openbsd=f3c338f2bd5a53e99e8ad7d5dc4fc5073c922e3ccfa2f4ad0822d1563b056e0e
x64netbsd=d531ee709fef728ba1376320ca18a5864ddd70fb9b3f60e7c639013d14519fdb
x64musl=d531ee709fef728ba1376320ca18a5864ddd70fb9b3f60e7c639013d14519fdb
x64glibc=d531ee709fef728ba1376320ca18a5864ddd70fb9b3f60e7c639013d14519fdb
x64linux=d531ee709fef728ba1376320ca18a5864ddd70fb9b3f60e7c639013d14519fdb
x64elf=d531ee709fef728ba1376320ca18a5864ddd70fb9b3f60e7c639013d14519fdb
x64v1mac=41c0d1fecd561efdcbf2a04ec897ee9eb2d83c1de1dfb729e55e45aeea072761
x64v1win=ddbf174a4a7f9579ce67822a1069d2bc24c7520756d3a1782796fc9f2849d387
x64v1mingw=ddbf174a4a7f9579ce67822a1069d2bc24c7520756d3a1782796fc9f2849d387
x64v1freebsd=76c77070d9e948862ec90d5d351521ab645971496ea076c49aa6aec43fd765a1
x64v1openbsd=f3c338f2bd5a53e99e8ad7d5dc4fc5073c922e3ccfa2f4ad0822d1563b056e0e
x64v1netbsd=d531ee709fef728ba1376320ca18a5864ddd70fb9b3f60e7c639013d14519fdb
x64v1musl=d531ee709fef728ba1376320ca18a5864ddd70fb9b3f60e7c639013d14519fdb
x64v1glibc=d531ee709fef728ba1376320ca18a5864ddd70fb9b3f60e7c639013d14519fdb
x64v1linux=d531ee709fef728ba1376320ca18a5864ddd70fb9b3f60e7c639013d14519fdb
x64v1elf=d531ee709fef728ba1376320ca18a5864ddd70fb9b3f60e7c639013d14519fdb
arm64mac=358b2a1cbe8dc747263fe6eb0c7ec90020e016d6a99f1d597459b84f60bd60ed
arm64win=51b1d4e82b024843be67902e0f3ad5d9ca9893bba113efc67f327ab9a8cc2471
arm64mingw=51b1d4e82b024843be67902e0f3ad5d9ca9893bba113efc67f327ab9a8cc2471
arm64linux=f061328284b7a842936e22531480f1b8ec6e3ec7c7ae0e112358c8bd4ff8d6eb
arm64musl=f061328284b7a842936e22531480f1b8ec6e3ec7c7ae0e112358c8bd4ff8d6eb
arm64glibc=f061328284b7a842936e22531480f1b8ec6e3ec7c7ae0e112358c8bd4ff8d6eb
arm64v1win=51b1d4e82b024843be67902e0f3ad5d9ca9893bba113efc67f327ab9a8cc2471
arm64v1mingw=51b1d4e82b024843be67902e0f3ad5d9ca9893bba113efc67f327ab9a8cc2471
arm64v1linux=f061328284b7a842936e22531480f1b8ec6e3ec7c7ae0e112358c8bd4ff8d6eb
arm64v1musl=f061328284b7a842936e22531480f1b8ec6e3ec7c7ae0e112358c8bd4ff8d6eb
arm64v1glibc=f061328284b7a842936e22531480f1b8ec6e3ec7c7ae0e112358c8bd4ff8d6eb
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

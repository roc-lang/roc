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
x64freebsd=9d98f0a873ab7940060016870ffe0268794f64e1c6f2b993ca0fa14bcf0c7fd7
x64openbsd=4a102fd271d872e340444d19a7124167398b5dee2c0a6cbeb8eda4b5d53d46a7
x64netbsd=079b407b66a71ec78e364d5699fd19f15b37f537289323ab5948084dc94412a5
x64musl=079b407b66a71ec78e364d5699fd19f15b37f537289323ab5948084dc94412a5
x64glibc=079b407b66a71ec78e364d5699fd19f15b37f537289323ab5948084dc94412a5
x64linux=079b407b66a71ec78e364d5699fd19f15b37f537289323ab5948084dc94412a5
x64elf=079b407b66a71ec78e364d5699fd19f15b37f537289323ab5948084dc94412a5
x64v1mac=53fc533331470ad5285dc14138194ffe5acc011f5799e7d4a71a629844bd2392
x64v1win=463b0bf98b73dcca4258152d38c061ddbac1432b7c1655f570bc8b1edec27f81
x64v1mingw=463b0bf98b73dcca4258152d38c061ddbac1432b7c1655f570bc8b1edec27f81
x64v1freebsd=9d98f0a873ab7940060016870ffe0268794f64e1c6f2b993ca0fa14bcf0c7fd7
x64v1openbsd=4a102fd271d872e340444d19a7124167398b5dee2c0a6cbeb8eda4b5d53d46a7
x64v1netbsd=079b407b66a71ec78e364d5699fd19f15b37f537289323ab5948084dc94412a5
x64v1musl=079b407b66a71ec78e364d5699fd19f15b37f537289323ab5948084dc94412a5
x64v1glibc=079b407b66a71ec78e364d5699fd19f15b37f537289323ab5948084dc94412a5
x64v1linux=079b407b66a71ec78e364d5699fd19f15b37f537289323ab5948084dc94412a5
x64v1elf=079b407b66a71ec78e364d5699fd19f15b37f537289323ab5948084dc94412a5
arm64mac=a9cb683fea8829136d1424a6bfaeb07de2bae6c5cafae2ed54e6580e919c6c50
arm64win=0cc16e29eb9420d931cee0cfec8167b05848474d5b1f79db4e0dbedeb0ee3bb6
arm64mingw=0cc16e29eb9420d931cee0cfec8167b05848474d5b1f79db4e0dbedeb0ee3bb6
arm64linux=ce9e422facccde944fab7b8c0a567b3abbe3333b1298c8bffd8fc70a9678cd34
arm64musl=ce9e422facccde944fab7b8c0a567b3abbe3333b1298c8bffd8fc70a9678cd34
arm64glibc=ce9e422facccde944fab7b8c0a567b3abbe3333b1298c8bffd8fc70a9678cd34
arm64v1win=0cc16e29eb9420d931cee0cfec8167b05848474d5b1f79db4e0dbedeb0ee3bb6
arm64v1mingw=0cc16e29eb9420d931cee0cfec8167b05848474d5b1f79db4e0dbedeb0ee3bb6
arm64v1linux=ce9e422facccde944fab7b8c0a567b3abbe3333b1298c8bffd8fc70a9678cd34
arm64v1musl=ce9e422facccde944fab7b8c0a567b3abbe3333b1298c8bffd8fc70a9678cd34
arm64v1glibc=ce9e422facccde944fab7b8c0a567b3abbe3333b1298c8bffd8fc70a9678cd34
arm32linux=60fc81959ad99d10295ddf07bc42c5e8659a2dd716ba12843adaced87894b4c4
arm32musl=60fc81959ad99d10295ddf07bc42c5e8659a2dd716ba12843adaced87894b4c4
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

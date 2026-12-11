# META
~~~ini
description=F32/F64 arithmetic, comparisons, and F64 to I64 conversion in host-called functions
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

main : F64, F32, I64 -> I64
main = |x, y, n| {
    scaled = x * 2.5 - I64.to_f64(n) / 3.0
    narrowed = F32.to_f64(y * 1.5 + 0.25)
    total = if scaled > narrowed { scaled - narrowed } else { narrowed + scaled }
    F64.to_i64_wrap(total)
}
~~~
## platform.roc
~~~roc
platform ""
    requires {} { main : F64, F32, I64 -> I64 }
    exposes []
    packages {}
    provides { "roc_main": main_for_host }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

main_for_host : F64, F32, I64 -> I64
main_for_host = main
~~~
# MONO
~~~roc
# platform
main_for_host = <required>

# app
main = |x, y, n| {
	scaled = x * 2.5 - to_f64(n) / 3
	narrowed = to_f64(y * 1.5 + 0.25)
	total = if (scaled > narrowed) {
		scaled - narrowed
	} else {
		narrowed + scaled
	}
	to_i64_wrap(total)
}

~~~
# DEV OUTPUT
~~~ini
x64mac=b7dc9a5387f5cd92516c8f59fb1363e2d11e315188079be5c5c0b50f420710b2
x64win=66a0475a456d216ea317f319d96f27e8fc1a143312bfc1fa888ff385bf2384b8
x64mingw=66a0475a456d216ea317f319d96f27e8fc1a143312bfc1fa888ff385bf2384b8
x64freebsd=91ae35d9c1650df4622fcaee26f7a72329b0838a227d7578b1825f5a7bb51766
x64openbsd=d4b4d5cd0d8d21e22a34e041294d7312068e9df45b71f2dc274dfd5ca7b6f98e
x64netbsd=6905497c6016689532213f27ed8749bb1f13bfcd79b56f5497c45b0a8eeee481
x64musl=6905497c6016689532213f27ed8749bb1f13bfcd79b56f5497c45b0a8eeee481
x64glibc=6905497c6016689532213f27ed8749bb1f13bfcd79b56f5497c45b0a8eeee481
x64linux=6905497c6016689532213f27ed8749bb1f13bfcd79b56f5497c45b0a8eeee481
x64elf=6905497c6016689532213f27ed8749bb1f13bfcd79b56f5497c45b0a8eeee481
x64v1mac=b7dc9a5387f5cd92516c8f59fb1363e2d11e315188079be5c5c0b50f420710b2
x64v1win=66a0475a456d216ea317f319d96f27e8fc1a143312bfc1fa888ff385bf2384b8
x64v1mingw=66a0475a456d216ea317f319d96f27e8fc1a143312bfc1fa888ff385bf2384b8
x64v1freebsd=91ae35d9c1650df4622fcaee26f7a72329b0838a227d7578b1825f5a7bb51766
x64v1openbsd=d4b4d5cd0d8d21e22a34e041294d7312068e9df45b71f2dc274dfd5ca7b6f98e
x64v1netbsd=6905497c6016689532213f27ed8749bb1f13bfcd79b56f5497c45b0a8eeee481
x64v1musl=6905497c6016689532213f27ed8749bb1f13bfcd79b56f5497c45b0a8eeee481
x64v1glibc=6905497c6016689532213f27ed8749bb1f13bfcd79b56f5497c45b0a8eeee481
x64v1linux=6905497c6016689532213f27ed8749bb1f13bfcd79b56f5497c45b0a8eeee481
x64v1elf=6905497c6016689532213f27ed8749bb1f13bfcd79b56f5497c45b0a8eeee481
arm64mac=3ae5c30692685985aaa539d4bd8df52462134730d1088b373e48421c2fdfdb31
arm64win=e3cc7d74fd0ee25dd16344b4a0d671783b98333db67adcdf8438344cf8d92d6e
arm64mingw=e3cc7d74fd0ee25dd16344b4a0d671783b98333db67adcdf8438344cf8d92d6e
arm64linux=4db160d75035709ce9549c623a85982b5e5e57b2026ba31805789a515031b765
arm64musl=4db160d75035709ce9549c623a85982b5e5e57b2026ba31805789a515031b765
arm64glibc=4db160d75035709ce9549c623a85982b5e5e57b2026ba31805789a515031b765
arm64v1win=e3cc7d74fd0ee25dd16344b4a0d671783b98333db67adcdf8438344cf8d92d6e
arm64v1mingw=e3cc7d74fd0ee25dd16344b4a0d671783b98333db67adcdf8438344cf8d92d6e
arm64v1linux=4db160d75035709ce9549c623a85982b5e5e57b2026ba31805789a515031b765
arm64v1musl=4db160d75035709ce9549c623a85982b5e5e57b2026ba31805789a515031b765
arm64v1glibc=4db160d75035709ce9549c623a85982b5e5e57b2026ba31805789a515031b765
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

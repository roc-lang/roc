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
x64mac=309d9d08e79488c7bd05890a4b10035595552822da0aad757c6d141491063fed
x64win=67b9732dc920eba87ecb69a6dc5aa46852f67eddb130fef5345b934e01e59538
x64mingw=67b9732dc920eba87ecb69a6dc5aa46852f67eddb130fef5345b934e01e59538
x64freebsd=c82495ad49bde9ebdecd85e6e51629ab178a665cb527f03ab2aeada070fd995b
x64openbsd=48c94d27c155da4844d0260b4790023052c7a4d0c16edd04c8e3fceb0dbbcb32
x64netbsd=45abf3cbf00e7497e52462020f44dd72934f361b02d0eeea0afdbba61f9c0379
x64musl=45abf3cbf00e7497e52462020f44dd72934f361b02d0eeea0afdbba61f9c0379
x64glibc=45abf3cbf00e7497e52462020f44dd72934f361b02d0eeea0afdbba61f9c0379
x64linux=45abf3cbf00e7497e52462020f44dd72934f361b02d0eeea0afdbba61f9c0379
x64elf=45abf3cbf00e7497e52462020f44dd72934f361b02d0eeea0afdbba61f9c0379
x64v1mac=309d9d08e79488c7bd05890a4b10035595552822da0aad757c6d141491063fed
x64v1win=67b9732dc920eba87ecb69a6dc5aa46852f67eddb130fef5345b934e01e59538
x64v1mingw=67b9732dc920eba87ecb69a6dc5aa46852f67eddb130fef5345b934e01e59538
x64v1freebsd=c82495ad49bde9ebdecd85e6e51629ab178a665cb527f03ab2aeada070fd995b
x64v1openbsd=48c94d27c155da4844d0260b4790023052c7a4d0c16edd04c8e3fceb0dbbcb32
x64v1netbsd=45abf3cbf00e7497e52462020f44dd72934f361b02d0eeea0afdbba61f9c0379
x64v1musl=45abf3cbf00e7497e52462020f44dd72934f361b02d0eeea0afdbba61f9c0379
x64v1glibc=45abf3cbf00e7497e52462020f44dd72934f361b02d0eeea0afdbba61f9c0379
x64v1linux=45abf3cbf00e7497e52462020f44dd72934f361b02d0eeea0afdbba61f9c0379
x64v1elf=45abf3cbf00e7497e52462020f44dd72934f361b02d0eeea0afdbba61f9c0379
arm64mac=5a52ccebab65b8b7cec82c93438f0fcce57678c6295df3d4802d028f45aad691
arm64win=4ca4247293472bf9eca0700287c09c50343a3aa28391fe2829a8e91b3379487a
arm64mingw=4ca4247293472bf9eca0700287c09c50343a3aa28391fe2829a8e91b3379487a
arm64linux=c83f9c3cfe6c6c2861d7d3d51e219bff4e20c9bb5f52853e9d7b95c7ed2b0dfa
arm64musl=c83f9c3cfe6c6c2861d7d3d51e219bff4e20c9bb5f52853e9d7b95c7ed2b0dfa
arm64glibc=c83f9c3cfe6c6c2861d7d3d51e219bff4e20c9bb5f52853e9d7b95c7ed2b0dfa
arm64v1win=4ca4247293472bf9eca0700287c09c50343a3aa28391fe2829a8e91b3379487a
arm64v1mingw=4ca4247293472bf9eca0700287c09c50343a3aa28391fe2829a8e91b3379487a
arm64v1linux=c83f9c3cfe6c6c2861d7d3d51e219bff4e20c9bb5f52853e9d7b95c7ed2b0dfa
arm64v1musl=c83f9c3cfe6c6c2861d7d3d51e219bff4e20c9bb5f52853e9d7b95c7ed2b0dfa
arm64v1glibc=c83f9c3cfe6c6c2861d7d3d51e219bff4e20c9bb5f52853e9d7b95c7ed2b0dfa
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

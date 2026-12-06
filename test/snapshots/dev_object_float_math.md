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
x64mac=e4d62219d58e9b85fdaf7eb96264276bb9f58fb3d9eea339b92f9d4d74630c07
x64win=ece21b4c9de8b496912e59f61ae47006b6fdf156a42efa9f964baf9da7a5029e
x64mingw=ece21b4c9de8b496912e59f61ae47006b6fdf156a42efa9f964baf9da7a5029e
x64freebsd=808388b2002fe0f4cceafb859eb66db185c2f0047f02c86e8dfbaf019b2fc889
x64openbsd=fbeafdb80412b0f3ff66db6e2f20f06772017a3ccfd0163c961d59dd3701ddeb
x64netbsd=7ca746509c5a2ac90b4dd5d6855475256ea639e23538259521f85a171c97989e
x64musl=7ca746509c5a2ac90b4dd5d6855475256ea639e23538259521f85a171c97989e
x64glibc=7ca746509c5a2ac90b4dd5d6855475256ea639e23538259521f85a171c97989e
x64linux=7ca746509c5a2ac90b4dd5d6855475256ea639e23538259521f85a171c97989e
x64elf=7ca746509c5a2ac90b4dd5d6855475256ea639e23538259521f85a171c97989e
x64v1mac=e4d62219d58e9b85fdaf7eb96264276bb9f58fb3d9eea339b92f9d4d74630c07
x64v1win=ece21b4c9de8b496912e59f61ae47006b6fdf156a42efa9f964baf9da7a5029e
x64v1mingw=ece21b4c9de8b496912e59f61ae47006b6fdf156a42efa9f964baf9da7a5029e
x64v1freebsd=808388b2002fe0f4cceafb859eb66db185c2f0047f02c86e8dfbaf019b2fc889
x64v1openbsd=fbeafdb80412b0f3ff66db6e2f20f06772017a3ccfd0163c961d59dd3701ddeb
x64v1netbsd=7ca746509c5a2ac90b4dd5d6855475256ea639e23538259521f85a171c97989e
x64v1musl=7ca746509c5a2ac90b4dd5d6855475256ea639e23538259521f85a171c97989e
x64v1glibc=7ca746509c5a2ac90b4dd5d6855475256ea639e23538259521f85a171c97989e
x64v1linux=7ca746509c5a2ac90b4dd5d6855475256ea639e23538259521f85a171c97989e
x64v1elf=7ca746509c5a2ac90b4dd5d6855475256ea639e23538259521f85a171c97989e
arm64mac=7f02fb730afcb78985f4dddc42017ed2b9404dbf244dc53495c7de9008cc331c
arm64win=9a56123e852749ecbe48433484cdb5837fd0a52486fc8bdd062c020ae7243652
arm64mingw=9a56123e852749ecbe48433484cdb5837fd0a52486fc8bdd062c020ae7243652
arm64linux=908850230de9cc127fd12f144edd10619e19ee4f182aa25f66ef8a4d474e23c4
arm64musl=908850230de9cc127fd12f144edd10619e19ee4f182aa25f66ef8a4d474e23c4
arm64glibc=908850230de9cc127fd12f144edd10619e19ee4f182aa25f66ef8a4d474e23c4
arm64v1win=9a56123e852749ecbe48433484cdb5837fd0a52486fc8bdd062c020ae7243652
arm64v1mingw=9a56123e852749ecbe48433484cdb5837fd0a52486fc8bdd062c020ae7243652
arm64v1linux=908850230de9cc127fd12f144edd10619e19ee4f182aa25f66ef8a4d474e23c4
arm64v1musl=908850230de9cc127fd12f144edd10619e19ee4f182aa25f66ef8a4d474e23c4
arm64v1glibc=908850230de9cc127fd12f144edd10619e19ee4f182aa25f66ef8a4d474e23c4
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

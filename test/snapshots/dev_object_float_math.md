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
x64mac=af02e6406f09822a1ef32ddeffd29fdf99ebcecd577c36302287ffe1fb263656
x64win=b632d3e59e6078b28f8b55efe8f87a04ea5bf8128a781c999dfb1c5f3190154d
x64mingw=b632d3e59e6078b28f8b55efe8f87a04ea5bf8128a781c999dfb1c5f3190154d
x64freebsd=ce42da64e2f595345b7f5be12a8edfda96f4aa86a6b0692a301b45e1de863215
x64openbsd=36e19bd742b8bf14b562342f0e311393e44255a8b86b3c81d1693576be50fcc1
x64netbsd=3661fb5d4b176f3eb59a1058ccb47d4d246c35295ce74f53ef351bbfeee0fd1f
x64musl=3661fb5d4b176f3eb59a1058ccb47d4d246c35295ce74f53ef351bbfeee0fd1f
x64glibc=3661fb5d4b176f3eb59a1058ccb47d4d246c35295ce74f53ef351bbfeee0fd1f
x64linux=3661fb5d4b176f3eb59a1058ccb47d4d246c35295ce74f53ef351bbfeee0fd1f
x64elf=3661fb5d4b176f3eb59a1058ccb47d4d246c35295ce74f53ef351bbfeee0fd1f
x64v1mac=af02e6406f09822a1ef32ddeffd29fdf99ebcecd577c36302287ffe1fb263656
x64v1win=b632d3e59e6078b28f8b55efe8f87a04ea5bf8128a781c999dfb1c5f3190154d
x64v1mingw=b632d3e59e6078b28f8b55efe8f87a04ea5bf8128a781c999dfb1c5f3190154d
x64v1freebsd=ce42da64e2f595345b7f5be12a8edfda96f4aa86a6b0692a301b45e1de863215
x64v1openbsd=36e19bd742b8bf14b562342f0e311393e44255a8b86b3c81d1693576be50fcc1
x64v1netbsd=3661fb5d4b176f3eb59a1058ccb47d4d246c35295ce74f53ef351bbfeee0fd1f
x64v1musl=3661fb5d4b176f3eb59a1058ccb47d4d246c35295ce74f53ef351bbfeee0fd1f
x64v1glibc=3661fb5d4b176f3eb59a1058ccb47d4d246c35295ce74f53ef351bbfeee0fd1f
x64v1linux=3661fb5d4b176f3eb59a1058ccb47d4d246c35295ce74f53ef351bbfeee0fd1f
x64v1elf=3661fb5d4b176f3eb59a1058ccb47d4d246c35295ce74f53ef351bbfeee0fd1f
arm64mac=18c1503b72452095c496db01e5d0d02592169cd7f49feedd2458139bf9eaea5e
arm64win=9759f754ebc4d08c2eb2990573d5cc1113faa902151a9af71f01e048e9a69cce
arm64mingw=9759f754ebc4d08c2eb2990573d5cc1113faa902151a9af71f01e048e9a69cce
arm64linux=839954806b87d787c047865fafe163729d3969d932410e133c25d62a5ff0eaed
arm64musl=839954806b87d787c047865fafe163729d3969d932410e133c25d62a5ff0eaed
arm64glibc=839954806b87d787c047865fafe163729d3969d932410e133c25d62a5ff0eaed
arm64v1win=9759f754ebc4d08c2eb2990573d5cc1113faa902151a9af71f01e048e9a69cce
arm64v1mingw=9759f754ebc4d08c2eb2990573d5cc1113faa902151a9af71f01e048e9a69cce
arm64v1linux=839954806b87d787c047865fafe163729d3969d932410e133c25d62a5ff0eaed
arm64v1musl=839954806b87d787c047865fafe163729d3969d932410e133c25d62a5ff0eaed
arm64v1glibc=839954806b87d787c047865fafe163729d3969d932410e133c25d62a5ff0eaed
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

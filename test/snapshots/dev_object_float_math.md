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
x64mac=77d87fe3200b10cfbefcb85bfc6557be990c70034cea73f959c844ff3339e49d
x64win=255062353a2ce56801d7fe24ab77d3a3a31ed71f85ad2ef7d41a7982d759ad66
x64mingw=255062353a2ce56801d7fe24ab77d3a3a31ed71f85ad2ef7d41a7982d759ad66
x64freebsd=8d7756f1576c9598e911a58ccc52f9f7ab6bc3d1898419008cee726100023e6b
x64openbsd=07f0e8ee500584508478057bb7829cf4ed85baa47b61ba9d2435ca26ac24dcf9
x64netbsd=ca56db17751bdad0111273b99f343ad2ece308c15c512103707e226242ab84ce
x64musl=ca56db17751bdad0111273b99f343ad2ece308c15c512103707e226242ab84ce
x64glibc=ca56db17751bdad0111273b99f343ad2ece308c15c512103707e226242ab84ce
x64linux=ca56db17751bdad0111273b99f343ad2ece308c15c512103707e226242ab84ce
x64elf=ca56db17751bdad0111273b99f343ad2ece308c15c512103707e226242ab84ce
x64v1mac=77d87fe3200b10cfbefcb85bfc6557be990c70034cea73f959c844ff3339e49d
x64v1win=255062353a2ce56801d7fe24ab77d3a3a31ed71f85ad2ef7d41a7982d759ad66
x64v1mingw=255062353a2ce56801d7fe24ab77d3a3a31ed71f85ad2ef7d41a7982d759ad66
x64v1freebsd=8d7756f1576c9598e911a58ccc52f9f7ab6bc3d1898419008cee726100023e6b
x64v1openbsd=07f0e8ee500584508478057bb7829cf4ed85baa47b61ba9d2435ca26ac24dcf9
x64v1netbsd=ca56db17751bdad0111273b99f343ad2ece308c15c512103707e226242ab84ce
x64v1musl=ca56db17751bdad0111273b99f343ad2ece308c15c512103707e226242ab84ce
x64v1glibc=ca56db17751bdad0111273b99f343ad2ece308c15c512103707e226242ab84ce
x64v1linux=ca56db17751bdad0111273b99f343ad2ece308c15c512103707e226242ab84ce
x64v1elf=ca56db17751bdad0111273b99f343ad2ece308c15c512103707e226242ab84ce
arm64mac=4b9c0a0e037ec60e15cea5490358eb65c4b62acc7dd7631bde2e23c41ac71382
arm64win=78b14e9b7b3f9feca201ed98ab9172f676f0e8b3140d34ceeb5798285eeacb0e
arm64mingw=78b14e9b7b3f9feca201ed98ab9172f676f0e8b3140d34ceeb5798285eeacb0e
arm64linux=dd639c85873f48b64fa43a02623df46684ae000ff5c144c31ca61cbcdeee3e99
arm64musl=dd639c85873f48b64fa43a02623df46684ae000ff5c144c31ca61cbcdeee3e99
arm64glibc=dd639c85873f48b64fa43a02623df46684ae000ff5c144c31ca61cbcdeee3e99
arm64v1win=78b14e9b7b3f9feca201ed98ab9172f676f0e8b3140d34ceeb5798285eeacb0e
arm64v1mingw=78b14e9b7b3f9feca201ed98ab9172f676f0e8b3140d34ceeb5798285eeacb0e
arm64v1linux=dd639c85873f48b64fa43a02623df46684ae000ff5c144c31ca61cbcdeee3e99
arm64v1musl=dd639c85873f48b64fa43a02623df46684ae000ff5c144c31ca61cbcdeee3e99
arm64v1glibc=dd639c85873f48b64fa43a02623df46684ae000ff5c144c31ca61cbcdeee3e99
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

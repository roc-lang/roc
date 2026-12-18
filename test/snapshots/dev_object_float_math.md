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
x64freebsd=7ce8c9907539309dac62f80beeafe8c9d2826242ff7562701265fdca88c93c78
x64openbsd=17f934317f8a05958d5915661effb0c04503559caf3f67e1fbfea8c7a50daf1f
x64netbsd=cbcd6d2a5a8455ea857b53fdcea584aa8397883098c0652f96f18b0d50d47261
x64musl=cbcd6d2a5a8455ea857b53fdcea584aa8397883098c0652f96f18b0d50d47261
x64glibc=cbcd6d2a5a8455ea857b53fdcea584aa8397883098c0652f96f18b0d50d47261
x64linux=cbcd6d2a5a8455ea857b53fdcea584aa8397883098c0652f96f18b0d50d47261
x64elf=cbcd6d2a5a8455ea857b53fdcea584aa8397883098c0652f96f18b0d50d47261
x64v1mac=77d87fe3200b10cfbefcb85bfc6557be990c70034cea73f959c844ff3339e49d
x64v1win=255062353a2ce56801d7fe24ab77d3a3a31ed71f85ad2ef7d41a7982d759ad66
x64v1mingw=255062353a2ce56801d7fe24ab77d3a3a31ed71f85ad2ef7d41a7982d759ad66
x64v1freebsd=7ce8c9907539309dac62f80beeafe8c9d2826242ff7562701265fdca88c93c78
x64v1openbsd=17f934317f8a05958d5915661effb0c04503559caf3f67e1fbfea8c7a50daf1f
x64v1netbsd=cbcd6d2a5a8455ea857b53fdcea584aa8397883098c0652f96f18b0d50d47261
x64v1musl=cbcd6d2a5a8455ea857b53fdcea584aa8397883098c0652f96f18b0d50d47261
x64v1glibc=cbcd6d2a5a8455ea857b53fdcea584aa8397883098c0652f96f18b0d50d47261
x64v1linux=cbcd6d2a5a8455ea857b53fdcea584aa8397883098c0652f96f18b0d50d47261
x64v1elf=cbcd6d2a5a8455ea857b53fdcea584aa8397883098c0652f96f18b0d50d47261
arm64mac=4b9c0a0e037ec60e15cea5490358eb65c4b62acc7dd7631bde2e23c41ac71382
arm64win=78b14e9b7b3f9feca201ed98ab9172f676f0e8b3140d34ceeb5798285eeacb0e
arm64mingw=78b14e9b7b3f9feca201ed98ab9172f676f0e8b3140d34ceeb5798285eeacb0e
arm64linux=b2a0d024a13b73f5f95a8f18f95527d24af5abaf5f331c120bbc1a0fe9b5d29d
arm64musl=b2a0d024a13b73f5f95a8f18f95527d24af5abaf5f331c120bbc1a0fe9b5d29d
arm64glibc=b2a0d024a13b73f5f95a8f18f95527d24af5abaf5f331c120bbc1a0fe9b5d29d
arm64v1win=78b14e9b7b3f9feca201ed98ab9172f676f0e8b3140d34ceeb5798285eeacb0e
arm64v1mingw=78b14e9b7b3f9feca201ed98ab9172f676f0e8b3140d34ceeb5798285eeacb0e
arm64v1linux=b2a0d024a13b73f5f95a8f18f95527d24af5abaf5f331c120bbc1a0fe9b5d29d
arm64v1musl=b2a0d024a13b73f5f95a8f18f95527d24af5abaf5f331c120bbc1a0fe9b5d29d
arm64v1glibc=b2a0d024a13b73f5f95a8f18f95527d24af5abaf5f331c120bbc1a0fe9b5d29d
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

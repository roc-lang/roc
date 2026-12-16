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
x64mac=da9eb9816a96389ed9ca1bc05867029ec430db17a9d9acb347367b769267c057
x64win=692e5419b54b204818b66312349b19f5c440d4a56b807d4be80faeb4063be4db
x64mingw=692e5419b54b204818b66312349b19f5c440d4a56b807d4be80faeb4063be4db
x64freebsd=dd3bace89696b43aa40a7cb4402fa2675c825b4dae201e7ffb66c109b040b894
x64openbsd=4460b0732f5ddff6d6634413eea9340345c67b27df99a9abfbe3fcdda06d2058
x64netbsd=d289794e65251bf882beec606b557fedf761079e92255ad7ab3ca28648f85efe
x64musl=d289794e65251bf882beec606b557fedf761079e92255ad7ab3ca28648f85efe
x64glibc=d289794e65251bf882beec606b557fedf761079e92255ad7ab3ca28648f85efe
x64linux=d289794e65251bf882beec606b557fedf761079e92255ad7ab3ca28648f85efe
x64elf=d289794e65251bf882beec606b557fedf761079e92255ad7ab3ca28648f85efe
x64v1mac=da9eb9816a96389ed9ca1bc05867029ec430db17a9d9acb347367b769267c057
x64v1win=692e5419b54b204818b66312349b19f5c440d4a56b807d4be80faeb4063be4db
x64v1mingw=692e5419b54b204818b66312349b19f5c440d4a56b807d4be80faeb4063be4db
x64v1freebsd=dd3bace89696b43aa40a7cb4402fa2675c825b4dae201e7ffb66c109b040b894
x64v1openbsd=4460b0732f5ddff6d6634413eea9340345c67b27df99a9abfbe3fcdda06d2058
x64v1netbsd=d289794e65251bf882beec606b557fedf761079e92255ad7ab3ca28648f85efe
x64v1musl=d289794e65251bf882beec606b557fedf761079e92255ad7ab3ca28648f85efe
x64v1glibc=d289794e65251bf882beec606b557fedf761079e92255ad7ab3ca28648f85efe
x64v1linux=d289794e65251bf882beec606b557fedf761079e92255ad7ab3ca28648f85efe
x64v1elf=d289794e65251bf882beec606b557fedf761079e92255ad7ab3ca28648f85efe
arm64mac=cfd0acfa2464402e3b2e8b6c5c1d91a9b81ed63b08c7343b9718804ebede2127
arm64win=871cfe414a9d5ac69717be0603bd27cd449e1716d4cf038a6b54d81110cde609
arm64mingw=871cfe414a9d5ac69717be0603bd27cd449e1716d4cf038a6b54d81110cde609
arm64linux=7af9277604f6e1a44ae7a560e9c24255ba6868fadf2e470c91f2b7c7d0146966
arm64musl=7af9277604f6e1a44ae7a560e9c24255ba6868fadf2e470c91f2b7c7d0146966
arm64glibc=7af9277604f6e1a44ae7a560e9c24255ba6868fadf2e470c91f2b7c7d0146966
arm64v1win=871cfe414a9d5ac69717be0603bd27cd449e1716d4cf038a6b54d81110cde609
arm64v1mingw=871cfe414a9d5ac69717be0603bd27cd449e1716d4cf038a6b54d81110cde609
arm64v1linux=7af9277604f6e1a44ae7a560e9c24255ba6868fadf2e470c91f2b7c7d0146966
arm64v1musl=7af9277604f6e1a44ae7a560e9c24255ba6868fadf2e470c91f2b7c7d0146966
arm64v1glibc=7af9277604f6e1a44ae7a560e9c24255ba6868fadf2e470c91f2b7c7d0146966
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

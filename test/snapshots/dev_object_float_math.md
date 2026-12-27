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
x64mac=f5dd164c89011cac92ee26314352a0f3b49e47b5fa62ee6a6a2eadc1f56d6038
x64win=4ecd1654547212b1ea257b041a2d58efedb63259c8624340635275890b815ae3
x64mingw=4ecd1654547212b1ea257b041a2d58efedb63259c8624340635275890b815ae3
x64freebsd=73c5e30fc59061c6394623dbbd5943ce219d8705368da8a2d1f44fb4e207e55c
x64openbsd=395f70e9b4054fb1aa0b91cb3d134bdcdf9202d3f71cdf51dfc0aa4ce028d367
x64netbsd=794596d77ba25145213368083a9b24242799e3237032b64451bdbc5dbd1db32e
x64musl=794596d77ba25145213368083a9b24242799e3237032b64451bdbc5dbd1db32e
x64glibc=794596d77ba25145213368083a9b24242799e3237032b64451bdbc5dbd1db32e
x64linux=794596d77ba25145213368083a9b24242799e3237032b64451bdbc5dbd1db32e
x64elf=794596d77ba25145213368083a9b24242799e3237032b64451bdbc5dbd1db32e
x64v1mac=f5dd164c89011cac92ee26314352a0f3b49e47b5fa62ee6a6a2eadc1f56d6038
x64v1win=4ecd1654547212b1ea257b041a2d58efedb63259c8624340635275890b815ae3
x64v1mingw=4ecd1654547212b1ea257b041a2d58efedb63259c8624340635275890b815ae3
x64v1freebsd=73c5e30fc59061c6394623dbbd5943ce219d8705368da8a2d1f44fb4e207e55c
x64v1openbsd=395f70e9b4054fb1aa0b91cb3d134bdcdf9202d3f71cdf51dfc0aa4ce028d367
x64v1netbsd=794596d77ba25145213368083a9b24242799e3237032b64451bdbc5dbd1db32e
x64v1musl=794596d77ba25145213368083a9b24242799e3237032b64451bdbc5dbd1db32e
x64v1glibc=794596d77ba25145213368083a9b24242799e3237032b64451bdbc5dbd1db32e
x64v1linux=794596d77ba25145213368083a9b24242799e3237032b64451bdbc5dbd1db32e
x64v1elf=794596d77ba25145213368083a9b24242799e3237032b64451bdbc5dbd1db32e
arm64mac=844820279636dd52b4ce3017df31fc3eff87f1ca6f3942e45e7a46c3c32aeb70
arm64win=222db637a93f609fc62963a4d98a49dcf98aef3d055ca1b8e96c2ce8881a27e6
arm64mingw=222db637a93f609fc62963a4d98a49dcf98aef3d055ca1b8e96c2ce8881a27e6
arm64linux=781f9f36380072583720c9a0fa8f90b2e74cfd10a5ab5d8ef91763d120d30759
arm64musl=781f9f36380072583720c9a0fa8f90b2e74cfd10a5ab5d8ef91763d120d30759
arm64glibc=781f9f36380072583720c9a0fa8f90b2e74cfd10a5ab5d8ef91763d120d30759
arm64v1win=222db637a93f609fc62963a4d98a49dcf98aef3d055ca1b8e96c2ce8881a27e6
arm64v1mingw=222db637a93f609fc62963a4d98a49dcf98aef3d055ca1b8e96c2ce8881a27e6
arm64v1linux=781f9f36380072583720c9a0fa8f90b2e74cfd10a5ab5d8ef91763d120d30759
arm64v1musl=781f9f36380072583720c9a0fa8f90b2e74cfd10a5ab5d8ef91763d120d30759
arm64v1glibc=781f9f36380072583720c9a0fa8f90b2e74cfd10a5ab5d8ef91763d120d30759
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

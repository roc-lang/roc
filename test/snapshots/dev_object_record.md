# META
~~~ini
description=Multiple provides entries with two entrypoints
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [name, score] { pf: platform "./platform.roc" }

name = "Alice"

score : I64
score = 42
~~~
## platform.roc
~~~roc
platform ""
    requires {} { name : Str, score : I64 }
    exposes []
    packages {}
    provides { "roc_name": name_for_host, "roc_score": score_for_host }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

name_for_host : Str
name_for_host = name

score_for_host : I64
score_for_host = score
~~~
# MONO
~~~roc
# platform
name_for_host = <required>
score_for_host = <required>

# app
name = "Alice"
score = 42

~~~
# DEV OUTPUT
~~~ini
x64mac=a404be3f5e38406a5cabf3595ab41d17f8458795081dc0097ea8c95ca85ee94d
x64win=80d9a48c5bc521430fd3d5f8d08043b48223f761e3f5ce29c461567e488cb1b1
x64mingw=80d9a48c5bc521430fd3d5f8d08043b48223f761e3f5ce29c461567e488cb1b1
x64freebsd=f47d65d2377b7210c4ea896fd4f01aa021812e959a7f1edb7547a62e713f4d6e
x64openbsd=68ce611b5e8ceab9ed3febe4f71c6fae7e39d76d9e7b311c8247d0db272dc55f
x64netbsd=f7b4ccfe37aaf10065c1344f0db1e9fba432b15b01999648b8de10bbd24fde09
x64musl=f7b4ccfe37aaf10065c1344f0db1e9fba432b15b01999648b8de10bbd24fde09
x64glibc=f7b4ccfe37aaf10065c1344f0db1e9fba432b15b01999648b8de10bbd24fde09
x64linux=f7b4ccfe37aaf10065c1344f0db1e9fba432b15b01999648b8de10bbd24fde09
x64elf=f7b4ccfe37aaf10065c1344f0db1e9fba432b15b01999648b8de10bbd24fde09
x64v1mac=a404be3f5e38406a5cabf3595ab41d17f8458795081dc0097ea8c95ca85ee94d
x64v1win=80d9a48c5bc521430fd3d5f8d08043b48223f761e3f5ce29c461567e488cb1b1
x64v1mingw=80d9a48c5bc521430fd3d5f8d08043b48223f761e3f5ce29c461567e488cb1b1
x64v1freebsd=f47d65d2377b7210c4ea896fd4f01aa021812e959a7f1edb7547a62e713f4d6e
x64v1openbsd=68ce611b5e8ceab9ed3febe4f71c6fae7e39d76d9e7b311c8247d0db272dc55f
x64v1netbsd=f7b4ccfe37aaf10065c1344f0db1e9fba432b15b01999648b8de10bbd24fde09
x64v1musl=f7b4ccfe37aaf10065c1344f0db1e9fba432b15b01999648b8de10bbd24fde09
x64v1glibc=f7b4ccfe37aaf10065c1344f0db1e9fba432b15b01999648b8de10bbd24fde09
x64v1linux=f7b4ccfe37aaf10065c1344f0db1e9fba432b15b01999648b8de10bbd24fde09
x64v1elf=f7b4ccfe37aaf10065c1344f0db1e9fba432b15b01999648b8de10bbd24fde09
arm64mac=134e3bd342cc2e71eb9de04c165a47a941cd9057c9311841981f0db164436a24
arm64win=f71fbe4398503e71cba82c09418df555313c4bfbf3355339be87cf6e1c260803
arm64mingw=f71fbe4398503e71cba82c09418df555313c4bfbf3355339be87cf6e1c260803
arm64linux=ceb38b87e651ec98a12c578505a4be82809e04545a4e23fd5607034ab5a81b5b
arm64musl=ceb38b87e651ec98a12c578505a4be82809e04545a4e23fd5607034ab5a81b5b
arm64glibc=ceb38b87e651ec98a12c578505a4be82809e04545a4e23fd5607034ab5a81b5b
arm64v1win=f71fbe4398503e71cba82c09418df555313c4bfbf3355339be87cf6e1c260803
arm64v1mingw=f71fbe4398503e71cba82c09418df555313c4bfbf3355339be87cf6e1c260803
arm64v1linux=ceb38b87e651ec98a12c578505a4be82809e04545a4e23fd5607034ab5a81b5b
arm64v1musl=ceb38b87e651ec98a12c578505a4be82809e04545a4e23fd5607034ab5a81b5b
arm64v1glibc=ceb38b87e651ec98a12c578505a4be82809e04545a4e23fd5607034ab5a81b5b
arm32linux=4bc15ee7b1fda2c33b5e75f6296535f49f1180ae76e1304faf061f80b31b588f
arm32musl=4bc15ee7b1fda2c33b5e75f6296535f49f1180ae76e1304faf061f80b31b588f
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

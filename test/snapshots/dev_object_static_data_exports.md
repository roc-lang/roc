# META
~~~ini
description=Provided non-function constants become readonly object data symbols
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [answer, table, names, tree] { pf: platform "./platform.roc" }

Tree : [Leaf(I64), Node(Box(Branch), Box(Branch))]
Branch : [BranchLeaf(I64), BranchPair(Box(I64), Box(I64))]

answer : I64
answer = 42

table : {
    user: {
        name: Str,
        tags: List(Str),
    },
    counts: (I64, I64),
    status: [Ok(Str), Err(Str)],
}
table = {
    user: {
        name: "Alice",
        tags: ["admin", "ops"],
    },
    counts: (3, 5),
    status: Ok("ready"),
}

names : List(List(Str))
names = [["Alice", "Bob"], [], ["Eve"]]

tree : Tree
tree =
    Node(
        Box.box(BranchLeaf(5)),
        Box.box(BranchPair(
            Box.box(7),
            Box.box(11),
        )),
    )
~~~
## platform.roc
~~~roc
platform ""
    requires {} {
        answer : I64,
        table : {
            user: {
                name: Str,
                tags: List(Str),
            },
            counts: (I64, I64),
            status: [Ok(Str), Err(Str)],
        },
        names : List(List(Str)),
        tree : [
            Leaf(I64),
            Node(
                Box([BranchLeaf(I64), BranchPair(Box(I64), Box(I64))]),
                Box([BranchLeaf(I64), BranchPair(Box(I64), Box(I64))]),
            ),
        ],
    }
    exposes []
    packages {}
    provides {
        "roc_answer": answer_for_host,
        "roc_table": table_for_host,
        "roc_names": names_for_host,
        "roc_tree": tree_for_host,
    }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

answer_for_host : I64
answer_for_host = answer

table_for_host : {
    user: {
        name: Str,
        tags: List(Str),
    },
    counts: (I64, I64),
    status: [Ok(Str), Err(Str)],
}
table_for_host = table

names_for_host : List(List(Str))
names_for_host = names

tree_for_host : [
    Leaf(I64),
    Node(
        Box([BranchLeaf(I64), BranchPair(Box(I64), Box(I64))]),
        Box([BranchLeaf(I64), BranchPair(Box(I64), Box(I64))]),
    ),
]
tree_for_host = tree
~~~
# MONO
~~~roc
# platform
answer_for_host = <required>
table_for_host = <required>
names_for_host = <required>
tree_for_host = <required>

# app
answer = 42
table = { user: { name: "Alice", tags: ["admin", "ops"] }, counts: (3, 5), status: Ok("ready") }
names = [["Alice", "Bob"], [], ["Eve"]]
tree = Node(box(BranchLeaf(5)), box(BranchPair(box(7), box(11))))

~~~
# DEV OUTPUT
~~~ini
x64mac=1e1a452706b5a18773febb5200978e3353c84dad7237ac5f3bd51bb341035dd6
x64win=2bd7bb75ec98af2a3e3ba359b720872be7987662db36498474514b58fe4e49de
x64mingw=2bd7bb75ec98af2a3e3ba359b720872be7987662db36498474514b58fe4e49de
x64freebsd=80418b721aba1634cf6706c6c6f46ca2f11141a405516704335c4e4f10c734d7
x64openbsd=3f4534a7e9d949e29c27bad326ee1935b568c194de8246ad7b9ffc4a577aa724
x64netbsd=810ec39b9359a964b64bbfa7b23f09a68e89cd8f78518f57fcfee39b29bc5b40
x64musl=810ec39b9359a964b64bbfa7b23f09a68e89cd8f78518f57fcfee39b29bc5b40
x64glibc=810ec39b9359a964b64bbfa7b23f09a68e89cd8f78518f57fcfee39b29bc5b40
x64linux=810ec39b9359a964b64bbfa7b23f09a68e89cd8f78518f57fcfee39b29bc5b40
x64elf=810ec39b9359a964b64bbfa7b23f09a68e89cd8f78518f57fcfee39b29bc5b40
x64v1mac=1e1a452706b5a18773febb5200978e3353c84dad7237ac5f3bd51bb341035dd6
x64v1win=2bd7bb75ec98af2a3e3ba359b720872be7987662db36498474514b58fe4e49de
x64v1mingw=2bd7bb75ec98af2a3e3ba359b720872be7987662db36498474514b58fe4e49de
x64v1freebsd=80418b721aba1634cf6706c6c6f46ca2f11141a405516704335c4e4f10c734d7
x64v1openbsd=3f4534a7e9d949e29c27bad326ee1935b568c194de8246ad7b9ffc4a577aa724
x64v1netbsd=810ec39b9359a964b64bbfa7b23f09a68e89cd8f78518f57fcfee39b29bc5b40
x64v1musl=810ec39b9359a964b64bbfa7b23f09a68e89cd8f78518f57fcfee39b29bc5b40
x64v1glibc=810ec39b9359a964b64bbfa7b23f09a68e89cd8f78518f57fcfee39b29bc5b40
x64v1linux=810ec39b9359a964b64bbfa7b23f09a68e89cd8f78518f57fcfee39b29bc5b40
x64v1elf=810ec39b9359a964b64bbfa7b23f09a68e89cd8f78518f57fcfee39b29bc5b40
arm64mac=5092638642b9ee148000e1f4706411162f509c937f2fa7599d1ca8ae7ab6f897
arm64win=90ea43b33f8150e1812f63b59577db60b0c239531e683a7b24366652f2c494e5
arm64mingw=90ea43b33f8150e1812f63b59577db60b0c239531e683a7b24366652f2c494e5
arm64linux=3e2aea834a9d720821f00f2f129d7b8f4bcb61f30f64d37a965a69d938bcb809
arm64musl=3e2aea834a9d720821f00f2f129d7b8f4bcb61f30f64d37a965a69d938bcb809
arm64glibc=3e2aea834a9d720821f00f2f129d7b8f4bcb61f30f64d37a965a69d938bcb809
arm64v1win=90ea43b33f8150e1812f63b59577db60b0c239531e683a7b24366652f2c494e5
arm64v1mingw=90ea43b33f8150e1812f63b59577db60b0c239531e683a7b24366652f2c494e5
arm64v1linux=3e2aea834a9d720821f00f2f129d7b8f4bcb61f30f64d37a965a69d938bcb809
arm64v1musl=3e2aea834a9d720821f00f2f129d7b8f4bcb61f30f64d37a965a69d938bcb809
arm64v1glibc=3e2aea834a9d720821f00f2f129d7b8f4bcb61f30f64d37a965a69d938bcb809
arm32linux=c98bcea32a9535107f2dd22361d42af56d08e24fb71d67a8e783d6a3e651ac54
arm32musl=c98bcea32a9535107f2dd22361d42af56d08e24fb71d67a8e783d6a3e651ac54
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

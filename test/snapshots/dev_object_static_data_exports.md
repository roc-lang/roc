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
x64freebsd=0e49a20d009a4c92d601b8d40f77ba628828a243238bb38edafa73d261822b45
x64openbsd=5ac99fa3d235136f35502afea5b58cbe22784a7aecb2d870885cedd79f0254f0
x64netbsd=5f1f5d5ee61c565056aca1cc3a054a2f92e2e4f51bac2be99cab8d7dfd01f6b0
x64musl=5f1f5d5ee61c565056aca1cc3a054a2f92e2e4f51bac2be99cab8d7dfd01f6b0
x64glibc=5f1f5d5ee61c565056aca1cc3a054a2f92e2e4f51bac2be99cab8d7dfd01f6b0
x64linux=5f1f5d5ee61c565056aca1cc3a054a2f92e2e4f51bac2be99cab8d7dfd01f6b0
x64elf=5f1f5d5ee61c565056aca1cc3a054a2f92e2e4f51bac2be99cab8d7dfd01f6b0
x64v1mac=1e1a452706b5a18773febb5200978e3353c84dad7237ac5f3bd51bb341035dd6
x64v1win=2bd7bb75ec98af2a3e3ba359b720872be7987662db36498474514b58fe4e49de
x64v1mingw=2bd7bb75ec98af2a3e3ba359b720872be7987662db36498474514b58fe4e49de
x64v1freebsd=0e49a20d009a4c92d601b8d40f77ba628828a243238bb38edafa73d261822b45
x64v1openbsd=5ac99fa3d235136f35502afea5b58cbe22784a7aecb2d870885cedd79f0254f0
x64v1netbsd=5f1f5d5ee61c565056aca1cc3a054a2f92e2e4f51bac2be99cab8d7dfd01f6b0
x64v1musl=5f1f5d5ee61c565056aca1cc3a054a2f92e2e4f51bac2be99cab8d7dfd01f6b0
x64v1glibc=5f1f5d5ee61c565056aca1cc3a054a2f92e2e4f51bac2be99cab8d7dfd01f6b0
x64v1linux=5f1f5d5ee61c565056aca1cc3a054a2f92e2e4f51bac2be99cab8d7dfd01f6b0
x64v1elf=5f1f5d5ee61c565056aca1cc3a054a2f92e2e4f51bac2be99cab8d7dfd01f6b0
arm64mac=5092638642b9ee148000e1f4706411162f509c937f2fa7599d1ca8ae7ab6f897
arm64win=90ea43b33f8150e1812f63b59577db60b0c239531e683a7b24366652f2c494e5
arm64mingw=90ea43b33f8150e1812f63b59577db60b0c239531e683a7b24366652f2c494e5
arm64linux=213e717cbab43bbe9ab5f34560f81a52dd5b0cda28f4a4c9ed5e2370d26522f0
arm64musl=213e717cbab43bbe9ab5f34560f81a52dd5b0cda28f4a4c9ed5e2370d26522f0
arm64glibc=213e717cbab43bbe9ab5f34560f81a52dd5b0cda28f4a4c9ed5e2370d26522f0
arm64v1win=90ea43b33f8150e1812f63b59577db60b0c239531e683a7b24366652f2c494e5
arm64v1mingw=90ea43b33f8150e1812f63b59577db60b0c239531e683a7b24366652f2c494e5
arm64v1linux=213e717cbab43bbe9ab5f34560f81a52dd5b0cda28f4a4c9ed5e2370d26522f0
arm64v1musl=213e717cbab43bbe9ab5f34560f81a52dd5b0cda28f4a4c9ed5e2370d26522f0
arm64v1glibc=213e717cbab43bbe9ab5f34560f81a52dd5b0cda28f4a4c9ed5e2370d26522f0
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

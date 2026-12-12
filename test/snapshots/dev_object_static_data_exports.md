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
x64mac=70ada623dc40a1a4220bcc067f3ff6b67e49d8e7fff2233f8ac4ca3279adbe61
x64win=2bd7bb75ec98af2a3e3ba359b720872be7987662db36498474514b58fe4e49de
x64mingw=2bd7bb75ec98af2a3e3ba359b720872be7987662db36498474514b58fe4e49de
x64freebsd=b252bdefc4b5d44eb123e2f3167942240b237045ac00a52a571963617f4d657c
x64openbsd=03cfb8648f43e79c3a790090de7601700ec6d3f777c77a3cbc7594f92147924c
x64netbsd=ace985fb503d08df55cc2b196f365907eeb767f104732dcd6111a3aec32b9698
x64musl=ace985fb503d08df55cc2b196f365907eeb767f104732dcd6111a3aec32b9698
x64glibc=ace985fb503d08df55cc2b196f365907eeb767f104732dcd6111a3aec32b9698
x64linux=ace985fb503d08df55cc2b196f365907eeb767f104732dcd6111a3aec32b9698
x64elf=ace985fb503d08df55cc2b196f365907eeb767f104732dcd6111a3aec32b9698
x64v1mac=70ada623dc40a1a4220bcc067f3ff6b67e49d8e7fff2233f8ac4ca3279adbe61
x64v1win=2bd7bb75ec98af2a3e3ba359b720872be7987662db36498474514b58fe4e49de
x64v1mingw=2bd7bb75ec98af2a3e3ba359b720872be7987662db36498474514b58fe4e49de
x64v1freebsd=b252bdefc4b5d44eb123e2f3167942240b237045ac00a52a571963617f4d657c
x64v1openbsd=03cfb8648f43e79c3a790090de7601700ec6d3f777c77a3cbc7594f92147924c
x64v1netbsd=ace985fb503d08df55cc2b196f365907eeb767f104732dcd6111a3aec32b9698
x64v1musl=ace985fb503d08df55cc2b196f365907eeb767f104732dcd6111a3aec32b9698
x64v1glibc=ace985fb503d08df55cc2b196f365907eeb767f104732dcd6111a3aec32b9698
x64v1linux=ace985fb503d08df55cc2b196f365907eeb767f104732dcd6111a3aec32b9698
x64v1elf=ace985fb503d08df55cc2b196f365907eeb767f104732dcd6111a3aec32b9698
arm64mac=e5bf5593ae1b4fc632f82ec5a2332ffe36196dfb1c60ae3cab307f8e07d1f0f5
arm64win=90ea43b33f8150e1812f63b59577db60b0c239531e683a7b24366652f2c494e5
arm64mingw=90ea43b33f8150e1812f63b59577db60b0c239531e683a7b24366652f2c494e5
arm64linux=ede03be8d51c7aa7a8f3fd3e4db4a9266121c9feb61645710608d9a125d60c3a
arm64musl=ede03be8d51c7aa7a8f3fd3e4db4a9266121c9feb61645710608d9a125d60c3a
arm64glibc=ede03be8d51c7aa7a8f3fd3e4db4a9266121c9feb61645710608d9a125d60c3a
arm64v1win=90ea43b33f8150e1812f63b59577db60b0c239531e683a7b24366652f2c494e5
arm64v1mingw=90ea43b33f8150e1812f63b59577db60b0c239531e683a7b24366652f2c494e5
arm64v1linux=ede03be8d51c7aa7a8f3fd3e4db4a9266121c9feb61645710608d9a125d60c3a
arm64v1musl=ede03be8d51c7aa7a8f3fd3e4db4a9266121c9feb61645710608d9a125d60c3a
arm64v1glibc=ede03be8d51c7aa7a8f3fd3e4db4a9266121c9feb61645710608d9a125d60c3a
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

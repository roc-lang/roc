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
x64mac=96d012b1d7ef18501547bf47c7768e265d90c8f18fb75cabeb086731bf00a58d
x64win=9223707964878fb425a1e7d066f786ecb9800f0a1169a9a49853ca377ba7d2ac
x64mingw=9223707964878fb425a1e7d066f786ecb9800f0a1169a9a49853ca377ba7d2ac
x64freebsd=76972e05b7f8ef640bae58b7be0accbdb87ab39f0bf728f2745086ae2dc0b3e0
x64openbsd=086f103bc2d6e1d55c41bef053a3fb072016d8420dae6e56a3294772df4609c6
x64netbsd=deac160bf7665942a210bb41968c9cd7c6b93330081f61a3f8ff2f00faf530ba
x64musl=deac160bf7665942a210bb41968c9cd7c6b93330081f61a3f8ff2f00faf530ba
x64glibc=deac160bf7665942a210bb41968c9cd7c6b93330081f61a3f8ff2f00faf530ba
x64linux=deac160bf7665942a210bb41968c9cd7c6b93330081f61a3f8ff2f00faf530ba
x64elf=deac160bf7665942a210bb41968c9cd7c6b93330081f61a3f8ff2f00faf530ba
x64v1mac=96d012b1d7ef18501547bf47c7768e265d90c8f18fb75cabeb086731bf00a58d
x64v1win=9223707964878fb425a1e7d066f786ecb9800f0a1169a9a49853ca377ba7d2ac
x64v1mingw=9223707964878fb425a1e7d066f786ecb9800f0a1169a9a49853ca377ba7d2ac
x64v1freebsd=76972e05b7f8ef640bae58b7be0accbdb87ab39f0bf728f2745086ae2dc0b3e0
x64v1openbsd=086f103bc2d6e1d55c41bef053a3fb072016d8420dae6e56a3294772df4609c6
x64v1netbsd=deac160bf7665942a210bb41968c9cd7c6b93330081f61a3f8ff2f00faf530ba
x64v1musl=deac160bf7665942a210bb41968c9cd7c6b93330081f61a3f8ff2f00faf530ba
x64v1glibc=deac160bf7665942a210bb41968c9cd7c6b93330081f61a3f8ff2f00faf530ba
x64v1linux=deac160bf7665942a210bb41968c9cd7c6b93330081f61a3f8ff2f00faf530ba
x64v1elf=deac160bf7665942a210bb41968c9cd7c6b93330081f61a3f8ff2f00faf530ba
arm64mac=b33ad6edd9d991844a332f5e0c980c32864f9997bc16a1fdba2c5b0af8719c7c
arm64win=f13cf52292f6c54b640c2e28c5d99bcf69003d8cccfa8e2f46513b0a0ce77ab2
arm64mingw=f13cf52292f6c54b640c2e28c5d99bcf69003d8cccfa8e2f46513b0a0ce77ab2
arm64linux=5af76d96f3bf13ade79cf3526026ba43e4d33b9789440792eb28818251d69526
arm64musl=5af76d96f3bf13ade79cf3526026ba43e4d33b9789440792eb28818251d69526
arm64glibc=5af76d96f3bf13ade79cf3526026ba43e4d33b9789440792eb28818251d69526
arm64v1win=f13cf52292f6c54b640c2e28c5d99bcf69003d8cccfa8e2f46513b0a0ce77ab2
arm64v1mingw=f13cf52292f6c54b640c2e28c5d99bcf69003d8cccfa8e2f46513b0a0ce77ab2
arm64v1linux=5af76d96f3bf13ade79cf3526026ba43e4d33b9789440792eb28818251d69526
arm64v1musl=5af76d96f3bf13ade79cf3526026ba43e4d33b9789440792eb28818251d69526
arm64v1glibc=5af76d96f3bf13ade79cf3526026ba43e4d33b9789440792eb28818251d69526
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

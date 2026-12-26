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
x64mac=75ff4d2b518d638320edd78f110cd60d335ed79f28d969dc40002ab20d664b80
x64win=1d7cc82655339ed6630678ed07a192bde569af4bffed301ab4d117c3b9cc9114
x64mingw=1d7cc82655339ed6630678ed07a192bde569af4bffed301ab4d117c3b9cc9114
x64freebsd=97a6fe172aa278894d904a24a6a435a62dd3253b88ece27e6610ef0f78bc162b
x64openbsd=40a15b6c63390769437dd6cbb4a3b607dc5bac560c9154507174527e00fd8072
x64netbsd=41755e31b9aee22489ff265be2dc9929621f714d8dc75c7d4dc661cc488c539b
x64musl=41755e31b9aee22489ff265be2dc9929621f714d8dc75c7d4dc661cc488c539b
x64glibc=41755e31b9aee22489ff265be2dc9929621f714d8dc75c7d4dc661cc488c539b
x64linux=41755e31b9aee22489ff265be2dc9929621f714d8dc75c7d4dc661cc488c539b
x64elf=41755e31b9aee22489ff265be2dc9929621f714d8dc75c7d4dc661cc488c539b
x64v1mac=75ff4d2b518d638320edd78f110cd60d335ed79f28d969dc40002ab20d664b80
x64v1win=1d7cc82655339ed6630678ed07a192bde569af4bffed301ab4d117c3b9cc9114
x64v1mingw=1d7cc82655339ed6630678ed07a192bde569af4bffed301ab4d117c3b9cc9114
x64v1freebsd=97a6fe172aa278894d904a24a6a435a62dd3253b88ece27e6610ef0f78bc162b
x64v1openbsd=40a15b6c63390769437dd6cbb4a3b607dc5bac560c9154507174527e00fd8072
x64v1netbsd=41755e31b9aee22489ff265be2dc9929621f714d8dc75c7d4dc661cc488c539b
x64v1musl=41755e31b9aee22489ff265be2dc9929621f714d8dc75c7d4dc661cc488c539b
x64v1glibc=41755e31b9aee22489ff265be2dc9929621f714d8dc75c7d4dc661cc488c539b
x64v1linux=41755e31b9aee22489ff265be2dc9929621f714d8dc75c7d4dc661cc488c539b
x64v1elf=41755e31b9aee22489ff265be2dc9929621f714d8dc75c7d4dc661cc488c539b
arm64mac=8f072d331da1523311ff926b351f211f186ef8e7c5b981ca03ef8506d057bcac
arm64win=9376b2e00bea80748465b4a7059a866febfbf5a3abf982d6cd8b11fc01260da7
arm64mingw=9376b2e00bea80748465b4a7059a866febfbf5a3abf982d6cd8b11fc01260da7
arm64linux=145130720cac626a41ec099d9a018bcbcf48ebe325be29dd64090565cb8e81ba
arm64musl=145130720cac626a41ec099d9a018bcbcf48ebe325be29dd64090565cb8e81ba
arm64glibc=145130720cac626a41ec099d9a018bcbcf48ebe325be29dd64090565cb8e81ba
arm64v1win=9376b2e00bea80748465b4a7059a866febfbf5a3abf982d6cd8b11fc01260da7
arm64v1mingw=9376b2e00bea80748465b4a7059a866febfbf5a3abf982d6cd8b11fc01260da7
arm64v1linux=145130720cac626a41ec099d9a018bcbcf48ebe325be29dd64090565cb8e81ba
arm64v1musl=145130720cac626a41ec099d9a018bcbcf48ebe325be29dd64090565cb8e81ba
arm64v1glibc=145130720cac626a41ec099d9a018bcbcf48ebe325be29dd64090565cb8e81ba
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~

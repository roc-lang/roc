app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Repro for https://github.com/roc-lang/roc/issues/13725.
# Binding `tpl` from `$d.tpls` before passing `$d` to `build`, then reading
# `tpl.holes` afterwards, must not keep `$d` shared across the call: `build`
# appends to `$d.nodes` in place, so the loop allocates a bounded number of
# times rather than copying `nodes` on every iteration.
Template : { bytes : List(U8), holes : List(List(U8)) }
Model : { nodes : List(U64), tpls : List(Template), count : U64 }

add_node : Model, U64 -> Model
add_node = |{ nodes, tpls, count }, n| { nodes: nodes.append(n), tpls, count }

build : Model, List(U8), U64 -> Model
build = |dom, bytes, at| {
    if at > 0 {
        return add_node(dom, bytes.len())
    }
    var $dom = add_node(dom, at)
    var $i = 0.U64
    while $i < 1 {
        $i = $i + 1
        $dom = build($dom, bytes, 1)
    }
    $dom
}

across_build : Model, U64 -> U64
across_build = |dom0, n| {
    var $d = dom0
    var $i = 0.U64
    while $i < n {
        tpl = $d.tpls.get(0) ?? crash "missing"
        d1 = build($d, tpl.bytes, 0)
        var $ht = 0.U64
        for h in tpl.holes {
            $ht = $ht + h.len()
        }
        $d = { ..d1, count: d1.count + $ht }
        $i = $i + 1
    }
    $d.nodes.len()
}

run! : Str => Str
run! = |input| {
    n = input.count_utf8_bytes() * 64
    seed = { nodes: [], tpls: [{ bytes: [1, 2, 3], holes: [] }], count: 0 }
    before = Host.alloc_count!()
    len = across_build(seed, n)
    allocations = Host.alloc_count!() - before
    # Geometric list growth needs only a handful of allocations for 2048
    # appends. Allow growth-policy variation, but not a copy per iteration.
    bounded = allocations <= 64
    "nodes: ${len.to_str()}, bounded allocations: ${Str.inspect(bounded)}, allocations: ${allocations.to_str()}"
}

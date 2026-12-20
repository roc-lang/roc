# Top-level and block-local polymorphic constant destructuring, weak
# destructures, and effectful closure reads (#13735 / #13740 / #13750).
PolymorphicConstantDestructure := [].{}

# Repro A: multi-binder top-level destructure with polymorphic and monomorphic binders
v_a : ([A], {})
v_a = (A, {})
(a_tag, a_empty) = v_a

# Repro B: weak top-level destructure (RHS is a call, so binders do not generalize)
empty : List(_a)
empty = []

id = |x| x

(b_list, b_empty) = id((empty, {}))
(b_fn, b_empty2) = id((|x| x, {}))

# Repro C: flipped binder order read at two wider closed tag unions
v_c : ({}, [B])
v_c = ({}, B)
(c_empty, c_tag) = v_c

f1 : [A, B]
f1 = c_tag

f2 : [B, C]
f2 = c_tag

# Repro D: two distinct polymorphic binders in one top-level destructure
v_d : ([B], [C])
v_d = (B, C)
(d_left, d_right) = v_d

d1 : [A, B]
d1 = d_left

d2 : [B, C]
d2 = d_right

# Comment 1: unannotated top-level tuple and record destructures
u_pair = (B, 0)
(ux, uy) = u_pair
{ rx, ry } = { rx: B, ry: 0 }

# Comment 2: block-local destructure of a polymorphic constant inside a top-level constant
z_local = {
    (lx, ly) = u_pair
    _ = lx
    ly
}

z_local_tags = {
    (lx, ly) = u_pair
    p : [A, B]
    p = lx
    q : [B, C]
    q = lx
    (p, q, ly)
}

# #13750: effectful closure reading a destructured polymorphic constant binder
v_eff : ({}, [A, B(Str)])
v_eff = ({}, A)
(_eff_empty, eff_tag) = v_eff

read_eff! : {} => [A, B(Str)]
read_eff! = |_| eff_tag

read_pure : {} -> [A, B(Str)]
read_pure = |_| eff_tag

expect (a_tag, a_empty) == (A, {})
expect (List.is_empty(b_list), b_empty) == (True, {})
expect (b_fn(42.U64), b_empty2) == (42, {})
expect (f1, f2, c_empty) == (B, B, {})
expect (d1, d2) == (B, C)
expect ux == B
expect uy == 0
expect rx == B
expect ry == 0
expect z_local == 0
expect z_local_tags == (B, B, 0)
expect read_pure({}) == A
expect! read_eff!({}) == A

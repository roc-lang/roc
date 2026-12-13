# Set property model

The `setOps` and `setCollisions` builtin targets share this local test package.
They generate up to 64 initial item bytes and compose up to 32 typed operations.
The low five bits are the equality key, keeping duplicates and full collision
clusters common while bounding every set to 32 distinct items. The remaining
bits distinguish equal representatives in the heap-backed target.

The reference model is a linear `List(U8)` of first-inserted representatives.
It uses independent linear membership and models removal by moving the last
entry into the removed position. It never uses Set or Dict to decide the
expected members or representatives.

Generated operations cover insertion, removal, reserve, release, clear,
filtering, union, intersection, difference, many-to-one maps, join_map with
empty and overlapping outputs, and construction from
an iterator containing Skip steps. Every intermediate state checks:

- Exact representatives and iteration order, length, emptiness, and every key's
  membership through both contains and subscript.
- Forward/reverse iteration, exact iterator size hints, and from_iter round trips.
- Fold order, fold_until without breaks, and a generated stopping position,
  including checking that callbacks stop after Break.
- Equality and hashing across reversed insertion order using nested sets, and
  inequality with a set of the same length that has one different member.
- Capacity lower bounds, additional reservation, clearing without shrinking,
  and release of excess or empty storage.

The input chooses unique mutation or retaining and rechecking the previous
version after each operation. `setCollisions` gives all keys the same hash,
uses equality that ignores the payload, and verifies heap strings and nested
lists in each retained representative. `setOps` uses ordinary U8 hashing.

A shared run also keeps its initial set alive until the end of the operation
sequence. Both the previous and initial snapshots must retain their original
capacity. The collision target constructs the heap keys from a runtime input
before measuring the operations. Each key holds two references to its payload.

## Local validation

Run deterministic examples, required goals and inventory seeds from the
repository root. To replay a particular failure, pass the saved bytes and a
single target.

```sh
python3 ci/builtin_oracles.py --roc zig-out/bin/roc --smoke setInsert setOps setCollisions
python3 ci/builtin_oracles.py --roc zig-out/bin/roc --replay finding.bin setOps
python3 ci/builtin_oracles.py --roc zig-out/bin/roc --bench setInsert setOps setCollisions
```

The separate `setInsert` target takes up to 512 bytes, with all 256 byte
values distinct as keys. A first-occurrence list supplies the expected
insertion order. Each check compares the length, order, membership of every
possible key and final emptiness after removal. It checks the retained
original again after removing all keys.

## Costs and controls

The operation regions exclude key construction, the right-hand set of a
binary operation, the reference model and mutation controls. The original
whole-property allocation ceilings remain in place for `setOps` and
`setCollisions`. Their additional operation budgets include both growing
arrays, per-key temporary sets used by `join_map` and space to copy reserved
storage when mutating a shared set. Inserting a duplicate or removing a
missing key must allocate nothing. The byte-set target allows 16 growth
events per backing array and bounded space for at most 256 distinct keys.

A goal prefixed with `mutant:` requires the unmodified observation to pass,
then the same checker must return the expected reason for the faulty one.
The smoke examples distinguish these changes.

| Example | Changed observation | Required rejection |
| --- | --- | --- |
| First representative | replace key 1 with the equal key 65 | WrongRepresentative |
| First representative | allocate during duplicate insertion | Copied |
| First representative | lose a nested string | CorruptPayload |
| First representative | drop a member, reverse insertion order or continue past Break | WrongCount, WrongOrder or WrongFold respectively |
| Backing aliases | observe the shorter result in the previous snapshot | WrongCount |
| Reserve and release | reserve one slot too few | TooSmall |
| Long cluster | copy the growing arrays on every insertion | OverBudget |
| Byte limits | report an incorrect membership or count duplicates | WrongPresence or WrongLength respectively |
| Grow to all keys | reverse the byte order or exceed allocation or byte bounds | WrongOrder, ExcessAllocs or ExcessBytes respectively |

## Growth workloads

Each workload doubles the number of input elements from 256 to 16384.
The key domain stays fixed, including the 32-key constant-hash cluster.
The linear bound applies to increasing the number of insertions with this
fixed domain. Growing the number of distinct colliding keys is a different
workload.

The migration used x86-64 Linux, ReleaseFast compiler `1d6190c3fd`,
roc-star 0.10.0 and applications built with `--opt=speed --debug`.
The byte-insertion workload passed the linear instruction-growth bound.
In a temporary copy of `setInsert.roc`, replacing `run: build` with the
following redundant scan violated the bound with a growth exponent of
1.99 and exit code 1.

```roc
run: |xs| {
    var $count = 0.U64
    for key in xs {
        $count = $count + xs.count_if(|item| item == key)
    }
    (build(xs), $count)
},
```

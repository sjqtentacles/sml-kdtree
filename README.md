# sml-kdtree

[![CI](https://github.com/sjqtentacles/sml-kdtree/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-kdtree/actions/workflows/ci.yml)

Balanced **k-d trees** for points in R^k in pure Standard ML — fast
**nearest-neighbour**, **k-nearest-neighbour**, axis-aligned **box** and
**radius** queries over real coordinates. No FFI, no external dependencies, no
randomness, and **deterministic, byte-identical** under both
[MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

## Status

- 66 assertions, green on MLton and Poly/ML (byte-identical output).
- Basis-library only; dependency-free (Layout A).
- Every query is cross-checked against an O(n) brute-force scan over hundreds
  of deterministic queries in 2-D and 3-D.

## Install

With [`smlpkg`](https://github.com/diku-dk/smlpkg):

```
smlpkg add github.com/sjqtentacles/sml-kdtree
smlpkg sync
```

Include the MLB from your own:

```
local
  $(SML_LIB)/basis/basis.mlb
  lib/github.com/sjqtentacles/sml-kdtree/... (via smlpkg)
in
  ...
end
```

This brings `structure KdTree` into scope.

## Quick start

```sml
(* points are real vectors as `real list`; the tree infers k from them *)
val pts = [[2.0,3.0],[5.0,4.0],[9.0,6.0],[4.0,7.0],[8.0,1.0],[7.0,2.0]]
val t = KdTree.fromPoints pts          (* each entry's value = its idx *)

(* nearest neighbour: an entry { idx, point, value } option *)
val SOME e = KdTree.nearest t [9.0, 2.0]   (* idx 4, point (8,1) *)

(* k-nearest, sorted ascending by (distance, idx) *)
val three = KdTree.knn 3 t [9.0, 2.0]      (* idx [4,5,2] *)

(* axis-aligned box query (inclusive corners), entries in idx order *)
val inBox = KdTree.inBox ([3.0,1.0],[8.0,5.0]) t   (* idx [1,4,5] *)

(* radius query (inclusive Euclidean distance) *)
val near = KdTree.withinRadius 2.0 t [8.0, 1.0]    (* idx [4,5] *)

(* payloads, not just indices *)
val tp = KdTree.fromList [([0.0,0.0],"a"), ([1.0,1.0],"b")]
```

## API (`signature KDTREE`)

```sml
type point = real list
type 'a tree
type 'a entry = { idx : int, point : point, value : 'a }

exception Empty
exception Dim of string
exception NonFinite of string   (* NaN or infinite coordinate, NaN radius *)

val euclideanSq : point * point -> real
val euclidean   : point * point -> real

(* construction *)
val fromList    : (point * 'a) list -> 'a tree   (* idx = list position *)
val fromPoints  : point list -> int tree         (* value = idx         *)
val isEmpty     : 'a tree -> bool
val size        : 'a tree -> int
val dim         : 'a tree -> int                 (* k; Empty if no points *)
val toList      : 'a tree -> 'a entry list       (* ascending idx        *)

(* queries (query dimension must equal the tree's k) *)
val nearest      : 'a tree -> point -> 'a entry option
val knn          : int -> 'a tree -> point -> 'a entry list   (* by (dist,idx) *)
val inBox        : point * point -> 'a tree -> 'a entry list   (* idx order *)
val withinRadius : real -> 'a tree -> point -> 'a entry list   (* idx order *)
```

### Conventions

- **Points** are `real list`; every point in one tree must share dimension k,
  otherwise `Dim` is raised. A query point's dimension must equal the tree's k,
  and k must be at least 1. NaN and infinite coordinates raise `NonFinite`
  (infinite box corners are allowed).
- **Construction** is by repeated median split on a rotating axis
  (`depth mod k`) under a total order on coordinates (then the full point, then
  `idx`), so the tree shape — and therefore every query result — is fully
  deterministic.
- **`idx`** is each point's 0-based position in the input list. Query results
  pin to *exact* index sets, so they are easy to assert.
- **Nearest / k-nearest** break distance ties toward the smallest `idx`,
  exactly matching a brute-force scan; `knn` returns entries sorted ascending
  by `(distance, idx)` and yields fewer than k only when the tree is smaller.
- **`inBox (lo, hi)`** is inclusive on both corners and raises `Dim` if
  `lo[i] > hi[i]`; **`withinRadius r`** is inclusive
  (`euclidean (q, p) <= r`, so a negative r finds nothing). Both
  return entries in ascending `idx` order.

## Build & test

```
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make example     # build + run examples/demo.sml
make clean
```

Both compilers run the same strict-TDD suite: hand-computed nearest / k-nearest
/ box / radius answers on a fixed 2-D set and a fixed 3-D set, plus a
**brute-force cross-check** — for each of 300 deterministic queries (generated
by a Word32 LCG), the tree's nearest, k-nearest, box and radius results must
equal an independent O(n) scan using the identical `(distance, idx)`
tie-break.

## Example

`make example` builds a k-d tree over 12 fixed 2-D points, reports the nearest
and 3-nearest neighbours of three fixed queries, and draws an ASCII map marking
one query (`Q`) and its three nearest neighbours (`o`). The output is
byte-identical under MLton and Poly/ML and is committed verbatim at
[`assets/queries.txt`](assets/queries.txt):

```
=== sml-kdtree demo ==========================================

Built a balanced k-d tree over 12 points in R^2.

Nearest-neighbour queries
Query (10.0, 5.0)
  nearest : idx 7 (11.0, 6.0)  d = 1.4142
  3-nearest:
      idx 7 (11.0, 6.0)  d = 1.4142
      idx 2 (9.0, 3.0)  d = 2.2361
      idx 10 (8.0, 9.0)  d = 4.4721

Query (4.0, 10.0)
  nearest : idx 8 (3.0, 11.0)  d = 1.4142
  3-nearest:
      idx 8 (3.0, 11.0)  d = 1.4142
      idx 1 (5.0, 8.0)  d = 2.2361
      idx 10 (8.0, 9.0)  d = 4.1231

Query (17.0, 4.0)
  nearest : idx 4 (15.0, 5.0)  d = 2.2361
  3-nearest:
      idx 4 (15.0, 5.0)  d = 2.2361
      idx 9 (16.0, 2.0)  d = 2.2361
      idx 5 (18.0, 9.0)  d = 5.0990

ASCII map  (Q = query (10.0, 5.0),  o = its 3-NN,  + = other points)

                                              
                                              
                                +             
        +                                     
                            +                 
                   o                     +    
             +                                
                                              
                          o                   
                        Q         +           
                                              
                     o                        
      +                             +         
                 +                            
                                              

==============================================================
```

### Poly/ML note

This repository is shipped as **CI Variant B**. Although k-d tree *structure*
is comparison-driven, the queries do real arithmetic (Euclidean distances,
splitting-plane tests on real coordinates), so — per the project playbook — it
is shipped as Variant B to be safe across compilers: CI builds Poly/ML 5.9.1
from source rather than using the Ubuntu package (Poly/ML 5.7.1), whose X86
code generator crashes (`asGenReg raised while compiling`) on heavy
real-arithmetic code. See `.github/workflows/ci.yml`.

## License

MIT — see [LICENSE](LICENSE).

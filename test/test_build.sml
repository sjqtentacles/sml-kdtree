(* test_build.sml -- construction, metadata, and traversal invariants. *)

structure BuildTests =
struct
  open Support
  structure K = KdTree

  val pts2d = [[2.0,3.0],[5.0,4.0],[9.0,6.0],[4.0,7.0],[8.0,1.0],[7.0,2.0]]

  fun run () =
    let
      val () = Harness.section "k-d tree construction"
      val t = K.fromPoints pts2d
      val () = Harness.checkInt "size = number of points" (6, K.size t)
      val () = Harness.checkInt "dim = 2" (2, K.dim t)
      val () = Harness.checkBool "non-empty tree" (false, K.isEmpty t)

      val () = Harness.section "toList recovers all entries in idx order"
      val entries = K.toList t
      val () = Harness.checkIntList "indices are 0..5 in order"
                 ([0,1,2,3,4,5], List.map #idx entries)
      val () = Harness.checkBool "fromPoints sets value = idx"
                 (true, List.all (fn e => #idx e = #value e) entries)
      val () = Harness.checkBool "points preserved"
                 (true, ListPair.allEq
                          (fn (e, p) => ListPair.allEq Real.== (#point e, p))
                          (entries, pts2d))

      val () = Harness.section "fromList carries payloads"
      val tl = K.fromList [([0.0,0.0],"a"), ([1.0,1.0],"b"), ([2.0,2.0],"c")]
      val () = Harness.checkStringList "payloads in idx order"
                 (["a","b","c"], List.map #value (K.toList tl))

      val () = Harness.section "construction edge cases"
      val () = Harness.checkRaises "empty list raises Empty"
                 (fn () => K.fromPoints [])
      val () = Harness.checkRaises "ragged points raise Dim"
                 (fn () => K.fromPoints [[1.0,2.0],[3.0]])
      val () = raisesDim "zero-dimensional point raises Dim"
                 (fn () => K.fromPoints [[]])
      val () = raisesDim "zero-dimensional points raise Dim (fromList)"
                 (fn () => K.fromList [([],"a"),([],"b")])
      val () = nonFinite "NaN coordinate raises NonFinite"
                 (fn () => K.fromPoints [[nan],[1.0]])
      val () = nonFinite "single NaN point raises NonFinite"
                 (fn () => K.fromPoints [[0.0,nan]])
      val () = nonFinite "infinite coordinate raises NonFinite"
                 (fn () => K.fromList [([Real.posInf],"a"),([1.0],"b")])

      val () = Harness.section "3-D tree builds and reports dim 3"
      val t3 = K.fromPoints [[1.0,1.0,1.0],[2.0,2.0,2.0],[3.0,3.0,3.0]]
      val () = Harness.checkInt "dim = 3" (3, K.dim t3)
      val () = Harness.checkInt "size = 3" (3, K.size t3)
    in
      ()
    end
end

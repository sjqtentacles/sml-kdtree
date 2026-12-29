(* test_range.sml -- axis-aligned box and radius queries.

   Known answers on the 2-D set, then deterministic cross-checks of both query
   kinds against brute-force filters over 300 random boxes / radius queries. *)

structure RangeTests =
struct
  open Support
  structure K = KdTree

  val pts2d = [[2.0,3.0],[5.0,4.0],[9.0,6.0],[4.0,7.0],[8.0,1.0],[7.0,2.0]]
  val pts3d = [[1.0,1.0,1.0],[2.0,2.0,2.0],[3.0,3.0,3.0],
               [0.0,5.0,0.0],[5.0,0.0,5.0],[4.0,4.0,1.0]]

  fun run () =
    let
      val t2 = K.fromPoints pts2d
      val t3 = K.fromPoints pts3d

      val () = Harness.section "box query (known answers)"
      val () = Harness.checkIntList "box [3,1]-[8,5] contains idx 1,4,5"
                 ([1,4,5], idxOf (K.inBox ([3.0,1.0],[8.0,5.0]) t2))
      val () = Harness.checkIntList "box [0,0]-[10,10] contains everything"
                 ([0,1,2,3,4,5], idxOf (K.inBox ([0.0,0.0],[10.0,10.0]) t2))
      val () = Harness.checkIntList "empty box (no points) -> []"
                 ([], idxOf (K.inBox ([100.0,100.0],[200.0,200.0]) t2))
      val () = Harness.checkRaises "inverted box raises Dim"
                 (fn () => K.inBox ([5.0,5.0],[1.0,1.0]) t2)

      val () = Harness.section "radius query (known answers)"
      (* around (8,1): idx4=(8,1) d=0, idx5=(7,2) d=sqrt2~1.41, within r=2 *)
      val () = Harness.checkIntList "radius 2 around (8,1) = [4,5]"
                 ([4,5], idxOf (K.withinRadius 2.0 t2 [8.0,1.0]))
      val () = Harness.checkIntList "radius 0.5 around (5,4) = [1]"
                 ([1], idxOf (K.withinRadius 0.5 t2 [5.0,4.0]))
      val () = Harness.checkIntList "huge radius returns all in idx order"
                 ([0,1,2,3,4,5], idxOf (K.withinRadius 1000.0 t2 [0.0,0.0]))
      (* the distance of each point is itself an inclusive radius, although its
         square can round below the squared distance *)
      val () = Harness.checkIntList "radius equal to the distance sqrt 13"
                 ([0], idxOf (K.withinRadius (K.euclidean ([0.0,0.0],[2.0,3.0]))
                                (K.fromPoints [[2.0,3.0]]) [0.0,0.0]))
      val boundaryOk =
        List.all
          (fn q =>
             List.all
               (fn p => let val r = K.euclidean (q, p)
                        in idxOf (K.withinRadius r t2 q) = bruteRadius r pts2d q end)
               pts2d)
          (queries (100, 2, ~1.0, 11.0, 0w44444))
      val () = Harness.check "every point is within its own distance" boundaryOk
      val () = Harness.checkIntList "negative radius returns []"
                 ([], idxOf (K.withinRadius ~2.0 t2 [8.0,1.0]))
      val () = Harness.checkIntList "radius 0 returns the point itself"
                 ([4], idxOf (K.withinRadius 0.0 t2 [8.0,1.0]))
      val () = Harness.checkIntList "infinite radius returns all"
                 ([0,1,2,3,4,5], idxOf (K.withinRadius Real.posInf t2 [8.0,1.0]))
      val () = Harness.checkIntList "radius 1.5e200 excludes distance 2e200"
                 ([1], idxOf (K.withinRadius 1.5E200
                                (K.fromPoints [[1E200],[0.0]]) [~1E200]))

      val () = Harness.section "non-finite ranges"
      val () = nonFinite "NaN radius" (fn () => K.withinRadius nan t2 [8.0,1.0])
      val () = nonFinite "NaN query" (fn () => K.withinRadius 1.0 t2 [nan,1.0])
      val () = nonFinite "NaN box corner"
                 (fn () => K.inBox ([nan,0.0],[1.0,1.0]) t2)
      val () = Harness.checkIntList "infinite box corners are allowed"
                 ([2,4,5], idxOf (K.inBox ([6.0,Real.negInf],
                                           [Real.posInf,Real.posInf]) t2))

      val () = Harness.section "box cross-check vs brute force (300 boxes)"
      val origins = queries (300, 2, ~1.0, 9.0, 0w11111)
      val boxOk =
        List.all
          (fn lo =>
             let val hi = List.map (fn x => x + 3.0) lo
             in idxOf (K.inBox (lo, hi) t2) = bruteInBox (lo, hi) pts2d end)
          origins
      val () = Harness.checkBool "2-D box matches brute force on all" (true, boxOk)

      val () = Harness.section "radius cross-check vs brute force (300 queries)"
      val qs2 = queries (300, 2, ~1.0, 11.0, 0w22222)
      val radOk2 =
        List.all
          (fn qq => idxOf (K.withinRadius 2.5 t2 qq) = bruteRadius 2.5 pts2d qq)
          qs2
      val () = Harness.checkBool "2-D radius matches brute force on all"
                 (true, radOk2)
      val qs3 = queries (300, 3, ~1.0, 6.0, 0w33333)
      val radOk3 =
        List.all
          (fn qq => idxOf (K.withinRadius 2.0 t3 qq) = bruteRadius 2.0 pts3d qq)
          qs3
      val () = Harness.checkBool "3-D radius matches brute force on all"
                 (true, radOk3)
    in
      ()
    end
end

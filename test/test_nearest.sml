(* test_nearest.sml -- nearest-neighbour and k-nearest queries.

   The known 2-D set (the classic k-d tree example) and a small 3-D set are
   checked against hand-computed answers, then a deterministic stream of 300
   random queries is cross-checked against an O(n) brute-force scan in both 2-D
   and 3-D. *)

structure NearestTests =
struct
  open Support
  structure K = KdTree

  val pts2d = [[2.0,3.0],[5.0,4.0],[9.0,6.0],[4.0,7.0],[8.0,1.0],[7.0,2.0]]
  val pts3d = [[1.0,1.0,1.0],[2.0,2.0,2.0],[3.0,3.0,3.0],
               [0.0,5.0,0.0],[5.0,0.0,5.0],[4.0,4.0,1.0]]

  fun idxOfOpt NONE = ~1
    | idxOfOpt (SOME e) = #idx e

  fun run () =
    let
      val t2 = K.fromPoints pts2d
      val t3 = K.fromPoints pts3d

      val () = Harness.section "nearest neighbour (known answers)"
      val q = [9.0, 2.0]
      val nn = K.nearest t2 q
      val () = Harness.checkInt "NN of (9,2) is idx 4 = (8,1)" (4, idxOfOpt nn)
      val () = checkApprox "NN distance = sqrt 2"
                 (Math.sqrt 2.0,
                  case nn of SOME e => K.euclidean (q, #point e) | NONE => ~1.0)
      val () = Harness.checkInt "NN of (2,3) is itself, idx 0"
                 (0, idxOfOpt (K.nearest t2 [2.0,3.0]))
      val () = Harness.checkInt "NN of (2,2,1) in 3-D is idx 1 = (2,2,2)"
                 (1, idxOfOpt (K.nearest t3 [2.0,2.0,1.0]))

      val () = Harness.section "k-nearest neighbours (known answers)"
      val () = Harness.checkIntList "3-NN of (9,2) = [4,5,2] by distance"
                 ([4,5,2], idxOf (K.knn 3 t2 [9.0,2.0]))
      val () = Harness.checkIntList "1-NN list = [4]"
                 ([4], idxOf (K.knn 1 t2 [9.0,2.0]))
      val () = Harness.checkIntList "k <= 0 returns []"
                 ([], idxOf (K.knn 0 t2 [9.0,2.0]))
      val () = Harness.checkInt "k > n is clamped to n"
                 (6, List.length (K.knn 100 t2 [0.0,0.0]))
      val () = Harness.checkBool "kNN sorted by nondecreasing distance"
                 (true,
                  let
                    val ds = List.map (fn e => K.euclidean ([0.0,0.0], #point e))
                                      (K.knn 6 t2 [0.0,0.0])
                    fun nondec [] = true
                      | nondec [_] = true
                      | nondec (a :: b :: r) = a <= b andalso nondec (b :: r)
                  in nondec ds end)

      val () = Harness.section "non-finite query points"
      val t1 = K.fromPoints [[0.0],[1.0],[2.0]]
      val () = nonFinite "nearest, NaN" (fn () => K.nearest t1 [nan])
      val () = nonFinite "nearest, infinity" (fn () => K.nearest t1 [Real.posInf])
      val () = nonFinite "nearest, NaN, two points"
                 (fn () => K.nearest (K.fromPoints [[0.0],[1.0]]) [nan])
      val () = nonFinite "knn, NaN" (fn () => K.knn 2 t1 [nan])

      val () = Harness.section "very large and very small coordinates"
      (* the squared distances overflow to infinity or underflow to 0 *)
      val () = Harness.checkInt "nearest, distances 2e200 and 1e200"
                 (1, idxOfOpt (K.nearest (K.fromPoints [[1E200],[0.0]]) [~1E200]))
      val () = Harness.checkInt "nearest, distances 2e~200 and 1e~200"
                 (1, idxOfOpt (K.nearest (K.fromPoints [[2E~200],[1E~200]]) [0.0]))
      val () = Harness.checkInt "nearest, distances beyond the largest real"
                 (1, idxOfOpt (K.nearest (K.fromPoints [[1.7E308],[1.5E308]]) [~1.7E308]))
      fun scaled c = List.map (List.map (fn x => c * x))
      fun checkScaled (name, c) =
        let
          val pts = scaled c pts2d
          val t = K.fromPoints pts
          val qs = queries (100, 2, ~1.0, 11.0, 0w97531)
        in
          Harness.check ("3-NN is unchanged at scale " ^ name)
            (List.all (fn q => idxOf (K.knn 3 t (List.map (fn x => c * x) q))
                               = bruteKnn 3 pts2d q) qs)
        end
      val () = checkScaled ("1e200", 1E200)
      val () = checkScaled ("1e~200", 1E~200)
      val () = checkScaled ("1e~161", 1E~161)
      val () = Harness.check "euclidean does not overflow"
                 (Real.abs (K.euclidean ([0.0,0.0],[3E200,4E200]) / 1E200 - 5.0) < 1E~9)
      val () = Harness.check "euclidean does not underflow"
                 (Real.abs (K.euclidean ([0.0,0.0],[3E~200,4E~200]) * 1E200 - 5.0) < 1E~9)

      val () = Harness.section "NN cross-check vs brute force (300 queries)"
      val qs2 = queries (300, 2, ~1.0, 11.0, 0w13579)
      val nnOk2 =
        List.all
          (fn qq => SOME (idxOfOpt (K.nearest t2 qq)) = bruteNearest pts2d qq)
          qs2
      val () = Harness.checkBool "2-D NN matches brute force on all" (true, nnOk2)

      val qs3 = queries (300, 3, ~1.0, 6.0, 0w24680)
      val nnOk3 =
        List.all
          (fn qq => SOME (idxOfOpt (K.nearest t3 qq)) = bruteNearest pts3d qq)
          qs3
      val () = Harness.checkBool "3-D NN matches brute force on all" (true, nnOk3)

      val () = Harness.section "kNN cross-check vs brute force (300 queries)"
      val knnOk2 =
        List.all (fn qq => idxOf (K.knn 3 t2 qq) = bruteKnn 3 pts2d qq) qs2
      val () = Harness.checkBool "2-D 3-NN matches brute force on all"
                 (true, knnOk2)
      val knnOk3 =
        List.all (fn qq => idxOf (K.knn 4 t3 qq) = bruteKnn 4 pts3d qq) qs3
      val () = Harness.checkBool "3-D 4-NN matches brute force on all"
                 (true, knnOk3)
    in
      ()
    end
end

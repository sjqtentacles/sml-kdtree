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

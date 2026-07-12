(* test_properties.sml -- property-based checks (sml-check, seed 0wx1) that
   every k-d tree query agrees with the O(n) brute-force references already
   defined in Support, over randomly generated point sets and query
   dimensions rather than just the fixed hand-picked point sets used by the
   other suites. Nearest-neighbour vs a naive linear scan is the single most
   valuable property here. *)

structure PropertyTests =
struct
  open Support
  structure K = KdTree

  val seed : Check.seed = 0wx1

  (* Reals are always shown via a FIXED-DECIMAL formatter (never
     Real.toString) so MLton and Poly/ML render identical counterexamples. *)
  fun fmtR r =
    let val r = if Real.== (r, 0.0) then 0.0 else r  (* normalize ~0.0 *)
    in Real.fmt (StringCvt.FIX (SOME 6)) r end

  fun showPoint p = "[" ^ String.concatWith "," (List.map fmtR p) ^ "]"
  fun showPoints pts = "[" ^ String.concatWith ";" (List.map showPoint pts) ^ "]"

  val genCoord = Check.realRange (~50.0, 50.0)
  fun genPoint dim = Check.listOfLen dim genCoord
  fun genPoints (dim, n) = Check.listOfLen n (genPoint dim)

  (* A dimension (1..3) and a small nonempty point set of that dimension. *)
  val genDimPts =
    Check.bind (Check.choose (1, 3)) (fn dim =>
      Check.bind (Check.choose (1, 8)) (fn n =>
        Check.map (fn pts => (dim, pts)) (genPoints (dim, n))))

  val genNearestCase =
    Check.bind genDimPts (fn (dim, pts) =>
      Check.map (fn q => (dim, pts, q)) (genPoint dim))
  fun showNearestCase (dim, pts, q) =
    "dim=" ^ Int.toString dim ^ " pts=" ^ showPoints pts ^ " q=" ^ showPoint q

  val genKnnCase =
    Check.bind genNearestCase (fn (dim, pts, q) =>
      Check.map (fn k => (dim, pts, q, k)) (Check.choose (1, 5)))
  fun showKnnCase (dim, pts, q, k) = showNearestCase (dim, pts, q) ^ " k=" ^ Int.toString k

  val genBoxCase =
    Check.bind genDimPts (fn (dim, pts) =>
      Check.bind (genPoint dim) (fn p1 =>
        Check.map (fn p2 => (dim, pts, p1, p2)) (genPoint dim)))
  fun showBoxCase (dim, pts, p1, p2) =
    "dim=" ^ Int.toString dim ^ " pts=" ^ showPoints pts
    ^ " p1=" ^ showPoint p1 ^ " p2=" ^ showPoint p2

  val genRadiusCase =
    Check.bind genNearestCase (fn (dim, pts, q) =>
      Check.map (fn r => (dim, pts, q, r)) (Check.realRange (0.0, 150.0)))
  fun showRadiusCase (dim, pts, q, r) = showNearestCase (dim, pts, q) ^ " r=" ^ fmtR r

  fun run () =
    let
      val () = Harness.section "properties: queries vs brute-force references"

      (* Nearest neighbour agrees with an O(n) linear scan -- the single
         most valuable property for a spatial index. *)
      val () =
        Harness.check "prop: nearest matches a brute-force linear scan"
          (case Check.quickCheck
                  (Check.forAll genNearestCase showNearestCase
                     (fn (_, pts, q) =>
                        let val tree = K.fromPoints pts
                        in
                          case (K.nearest tree q, bruteNearest pts q) of
                              (SOME e, SOME i) => #idx e = i
                            | (NONE, NONE) => true
                            | _ => false
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () =
        Harness.check "prop: knn matches a brute-force k-nearest scan"
          (case Check.quickCheck
                  (Check.forAll genKnnCase showKnnCase
                     (fn (_, pts, q, k) =>
                        let val tree = K.fromPoints pts
                        in idxOf (K.knn k tree q) = bruteKnn k pts q end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () =
        Harness.check "prop: inBox matches a brute-force box scan"
          (case Check.quickCheck
                  (Check.forAll genBoxCase showBoxCase
                     (fn (_, pts, p1, p2) =>
                        let
                          val lo = ListPair.map Real.min (p1, p2)
                          val hi = ListPair.map Real.max (p1, p2)
                          val tree = K.fromPoints pts
                        in
                          idxOf (K.inBox (lo, hi) tree) = bruteInBox (lo, hi) pts
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () =
        Harness.check "prop: withinRadius matches a brute-force radius scan"
          (case Check.quickCheck
                  (Check.forAll genRadiusCase showRadiusCase
                     (fn (_, pts, q, r) =>
                        let val tree = K.fromPoints pts
                        in idxOf (K.withinRadius r tree q) = bruteRadius r pts q end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () = Harness.section "properties: construction invariants"

      val () =
        Harness.check "prop: size = number of points and toList is idx 0..n-1"
          (case Check.quickCheck
                  (Check.forAll genDimPts (fn (dim, pts) => "dim=" ^ Int.toString dim ^ " pts=" ^ showPoints pts)
                     (fn (_, pts) =>
                        let
                          val tree = K.fromPoints pts
                          val n = List.length pts
                        in
                          K.size tree = n
                          andalso idxOf (K.toList tree) = List.tabulate (n, fn i => i)
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)
    in
      ()
    end
end

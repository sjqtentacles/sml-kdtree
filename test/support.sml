(* support.sml -- shared helpers for the sml-kdtree tests.

   Coordinates and distances are real, so distances are compared through an
   explicit epsilon (`approx`); returned *index sets* are integers and compared
   exactly. The key technique here is the brute-force cross-check: an O(n) scan
   that, for any query, computes the ground-truth nearest / k-nearest / in-box
   answer with the SAME (distance, idx) tie-break the tree uses, so the two must
   agree on every one of a deterministic stream of queries. *)

structure Support =
struct
  structure K = KdTree

  val eps = 1E~9
  fun approx (a, b) = Real.abs (a - b) <= eps
  fun checkApprox name (expected, actual) =
    Harness.check name (approx (expected, actual))

  (* index an input point list as (idx, point) pairs *)
  fun indexed pts =
    List.rev
      (#2 (List.foldl (fn (p, (i, acc)) => (i + 1, (i, p) :: acc)) (0, []) pts))

  (* candidate order: nearer first, ties to smaller idx *)
  fun candLess ((d1, i1), (d2, i2)) =
    case Real.compare (d1, d2) of
      LESS => true
    | EQUAL => i1 < i2
    | GREATER => false

  (* ground-truth nearest index for query q over point list pts *)
  fun bruteNearest pts q =
    let
      val cand =
        List.map (fn (i, p) => (K.euclideanSq (q, p), i)) (indexed pts)
    in
      case cand of
        [] => NONE
      | c :: cs =>
          SOME (#2 (List.foldl (fn (a, b) => if candLess (a, b) then a else b)
                               c cs))
    end

  (* a stable sort by candLess (insertion sort; test sets are small) *)
  fun sortCand xs =
    let
      fun ins (x, []) = [x]
        | ins (x, y :: ys) = if candLess (x, y) then x :: y :: ys
                             else y :: ins (x, ys)
    in
      List.foldl ins [] xs
    end

  fun bruteKnn k pts q =
    let
      val cand =
        List.map (fn (i, p) => (K.euclideanSq (q, p), i)) (indexed pts)
      val sorted = sortCand cand
      val taken = if List.length sorted > k then List.take (sorted, k)
                  else sorted
    in
      List.map #2 taken
    end

  fun bruteInBox (lo, hi) pts =
    let
      fun inside p =
        ListPair.all (fn (x : real, (l, h)) => l <= x andalso x <= h)
                     (p, ListPair.zip (lo, hi))
    in
      List.map #1 (List.filter (fn (_, p) => inside p) (indexed pts))
    end

  fun bruteRadius r pts q =
    List.map #1
      (List.filter (fn (_, p) => K.euclidean (q, p) <= r) (indexed pts))

  (* does f raise NonFinite / Dim? *)
  fun nonFinite name f =
    Harness.check name
      ((ignore (f ()); false) handle K.NonFinite _ => true | _ => false)
  fun raisesDim name f =
    Harness.check name
      ((ignore (f ()); false) handle K.Dim _ => true | _ => false)
  val nan = Real.posInf - Real.posInf

  (* idx lists from tree entries *)
  fun idxOf (es : 'a K.entry list) = List.map #idx es

  (* ---- a small deterministic LCG to generate query streams ----
     classic glibc constants on Word32, whose arithmetic is modulo 2^32 on both
     compilers (MLton's default int is only 32-bit, so a plain-int LCG would
     overflow); this gives the identical stream under MLton and Poly/ML. *)
  fun lcg (s : Word32.word) =
    Word32.+ (Word32.* (s, 0w1103515245), 0w12345)

  (* map an lcg state to a real in [lo, hi) using 16 high-ish bits. *)
  fun toReal (lo, hi) (s : Word32.word) =
    let
      val u = Word32.toInt (Word32.andb (Word32.>> (s, 0w9), 0wxFFFF))
    in
      lo + (real u / 65536.0) * (hi - lo)
    end

  (* generate `count` queries of dimension `dim` over [lo,hi]^dim. *)
  fun queries (count, dim, lo, hi, seed0 : Word32.word) =
    let
      fun mkPoint (0, s, acc) = (List.rev acc, s)
        | mkPoint (d, s, acc) =
            let val s' = lcg s in mkPoint (d - 1, s', toReal (lo, hi) s' :: acc) end
      fun loop (0, _, acc) = List.rev acc
        | loop (m, s, acc) =
            let val (p, s') = mkPoint (dim, s, [])
            in loop (m - 1, s', p :: acc) end
    in
      loop (count, seed0, [])
    end
end

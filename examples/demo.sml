(* demo.sml

   A deterministic tour of `sml-kdtree`: build a fixed 2-D point set, report the
   nearest neighbour and 3-nearest neighbours of several fixed queries, then
   draw an ASCII map marking one query and its neighbours. No randomness; the
   output is byte-identical under MLton and Poly/ML. Build with `make example`. *)

structure K = KdTree

fun fmt k x = Real.fmt (StringCvt.FIX (SOME k)) x
fun fmtD k x =
  let val s = fmt k x
  in if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s end
fun line s = print (s ^ "\n")

val pts =
  [ [2.0,2.0], [5.0,8.0], [9.0,3.0], [12.0,10.0], [15.0,5.0], [18.0,9.0]
  , [7.0,1.0], [11.0,6.0], [3.0,11.0], [16.0,2.0], [8.0,9.0], [14.0,12.0] ]
val tree = K.fromPoints pts

fun ptStr p = "(" ^ String.concatWith ", " (List.map (fmtD 1) p) ^ ")"

val () = line "=== sml-kdtree demo =========================================="
val () = line ""
val () = line ("Built a balanced k-d tree over " ^ Int.toString (K.size tree)
               ^ " points in R^" ^ Int.toString (K.dim tree) ^ ".")
val () = line ""

val queries = [[10.0,5.0], [4.0,10.0], [17.0,4.0]]

fun reportQuery q =
  let
    val nn = K.nearest tree q
    val k3 = K.knn 3 tree q
    val nnStr =
      case nn of
        NONE => "(none)"
      | SOME e => "idx " ^ Int.toString (#idx e) ^ " " ^ ptStr (#point e)
                  ^ "  d = " ^ fmtD 4 (K.euclidean (q, #point e))
    fun k3line e =
      "      idx " ^ Int.toString (#idx e) ^ " " ^ ptStr (#point e)
      ^ "  d = " ^ fmtD 4 (K.euclidean (q, #point e))
  in
    line ("Query " ^ ptStr q);
    line ("  nearest : " ^ nnStr);
    line ("  3-nearest:");
    List.app (fn e => line (k3line e)) k3;
    line ""
  end

val () = line "Nearest-neighbour queries"
val () = List.app reportQuery queries

(* ---- ASCII map for the first query and its 3 nearest neighbours ---- *)
val focus = hd queries
val neighbours = K.knn 3 tree focus
val nbIdx = List.map #idx neighbours

val gw = 44 and gh = 15
val minX = 0.0 and maxX = 20.0
val minY = 0.0 and maxY = 14.0
fun col x = Real.round ((x - minX) / (maxX - minX) * real (gw - 1))
fun row y = Real.round ((maxY - y) / (maxY - minY) * real (gh - 1))

val grid = Array.array (gh * gw, #" ")
fun place (r, c, ch) =
  if r >= 0 andalso r < gh andalso c >= 0 andalso c < gw
  then Array.update (grid, r * gw + c, ch) else ()

(* all points: 'o' for a neighbour of the focus query, '+' otherwise *)
val () =
  List.app
    (fn e =>
       let val x = List.nth (#point e, 0) and y = List.nth (#point e, 1)
           val ch = if List.exists (fn i => i = #idx e) nbIdx then #"o" else #"+"
       in place (row y, col x, ch) end)
    (K.toList tree)
(* the query marker *)
val () = place (row (List.nth (focus, 1)), col (List.nth (focus, 0)), #"Q")

val () = line ("ASCII map  (Q = query " ^ ptStr focus
               ^ ",  o = its 3-NN,  + = other points)")
val () = line ""
fun emitRow r =
  line ("  " ^ CharVector.tabulate (gw, fn c => Array.sub (grid, r * gw + c)))
val () = List.app emitRow (List.tabulate (gh, fn r => r))
val () = line ""
val () = line "=============================================================="

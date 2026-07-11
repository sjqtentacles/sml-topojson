(* demo.sml - compute a transform, round-trip GeoJSON point/line encodings
   through TopoJSON's quantized arc representation, and dedupe shared arcs.
   Reals are printed with a forced-decimal formatter (Real.fmt FIX, negative
   zero normalized) rather than Real.toString, so output is byte-identical
   under MLton and Poly/ML. *)

structure Tj = TopoJson

fun fmt d x =
  let val x' = if Real.== (x, 0.0) then 0.0 else x  (* normalize ~0.0 to 0.0 *)
  in Real.fmt (StringCvt.FIX (SOME d)) x' end
fun fmtPt (x, y) = "(" ^ fmt 4 x ^ "," ^ fmt 4 y ^ ")"
fun fmtPts pts = "[" ^ String.concatWith "," (List.map fmtPt pts) ^ "]"
fun fmtGeoPt p = "[" ^ String.concatWith "," (List.map (fmt 4) p) ^ "]"

val () = print "=== sml-topojson demo ===\n\n"

val () = print "-- transform: compute + apply/untransform round-trip --\n"
val tr = Tj.computeTransform {min = (~122.50, 37.70), max = (~122.35, 37.85)} 10000
val () = print ("  scale=(" ^ fmt 8 (#1 (#scale tr)) ^ "," ^ fmt 8 (#2 (#scale tr)) ^ ")"
                ^ "  translate=" ^ fmtPt (#translate tr) ^ "\n")
val quantized = Tj.untransform tr (~122.42, 37.77)
val roundTripped = Tj.applyTransform tr quantized
val () = print ("  (-122.42,37.77) -> quantized " ^ fmtPt quantized
                ^ " -> back " ^ fmtPt roundTripped ^ "\n")

val () = print "\n-- arc delta-encoding round-trip --\n"
val arc = [(0.0, 0.0), (1.0, 1.0), (3.0, 1.0), (3.0, 4.0)]
val deltas = Tj.quantizeArc arc
val restored = Tj.dequantizeArc deltas
val () = print ("  absolute = " ^ fmtPts arc ^ "\n")
val () = print ("  delta    = " ^ fmtPts deltas ^ "\n")
val () = print ("  restored = " ^ fmtPts restored ^ "\n")

val () = print "\n-- GeoJSON Point round-trip --\n"
val ptTopo = Tj.fromGeoJsonPoint [~122.4194, 37.7749]
val qpt = hd (hd (#arcs ptTopo))
val () = print ("  quantized = " ^ fmtPt qpt ^ "\n")
val () = print ("  recovered = " ^ fmtGeoPt (Tj.toGeoJsonPoint ptTopo qpt) ^ "\n")

val () = print "\n-- GeoJSON LineString round-trip (delta-encoded arc) --\n"
val line = [[~122.42, 37.77], [~122.41, 37.78], [~122.40, 37.76]]
val lineTopo = Tj.fromGeoJsonLine 10000 line
val () = print ("  arc points = " ^ Int.toString (List.length (hd (#arcs lineTopo))) ^ "\n")
val () = print ("  recovered  = ["
                ^ String.concatWith "," (List.map fmtGeoPt (Tj.toGeoJsonLine lineTopo))
                ^ "]\n")

val () = print "\n-- shared-arc dedup (extractArcs / reconstruct) --\n"
val lineA = [(0.0, 0.0), (1.0, 1.0), (2.0, 2.0)]
val lineB = [(2.0, 2.0), (3.0, 3.0)]
val lineC = lineA  (* identical to lineA: should share one arc *)
val (sharedArcs, indices) = Tj.extractArcs [lineA, lineB, lineC]
val () = print ("  input lines  = 3,  distinct arcs = " ^ Int.toString (List.length sharedArcs) ^ "\n")
val () = print ("  indices      = ["
                ^ String.concatWith ";"
                    (List.map (fn ix => "[" ^ String.concatWith "," (List.map Int.toString ix) ^ "]") indices)
                ^ "]\n")
fun eqPt ((a, b), (c, d)) = Real.== (a, c) andalso Real.== (b, d)
fun eqArc (xs, ys) = ListPair.allEq eqPt (xs, ys)
val rebuilt = Tj.reconstruct (sharedArcs, indices)
val matches = ListPair.allEq eqArc (rebuilt, [lineA, lineB, lineC])
val () = print ("  reconstruct matches originals = " ^ Bool.toString matches ^ "\n")

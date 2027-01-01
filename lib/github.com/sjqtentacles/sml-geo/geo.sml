(* geo.sml

   GeoJSON (RFC 7946) typed geometry model, parser, serializer, and
   bounding-box computation. Built on the vendored sml-json. *)

structure GeoJson :> GEO =
struct
  type pos = real list

  (* Real.fromString, but right on Poly/ML 5.9.2 for arm64 too: that returns
     half the value of many decimals that round to a power of two, such as
     2.220446049250313E~16 or 9223372036854775808.0. Text cut to 3 significant
     digits is not misread and is at most 1% low, which is enough to tell. Where
     Real.fromString is right this changes nothing. *)
  fun realFromString s =
    case Real.fromString s of
      NONE => NONE
    | SOME r =>
        if not (Real.== (Real.abs (#man (Real.toManExp r)), 0.5)) then SOME r
        else
          let
            fun cut (_, []) = []
              | cut (n, c :: cs) =
                  if c = #"e" orelse c = #"E" then c :: cs
                  else if not (Char.isDigit c) orelse (n = 0 andalso c = #"0")
                  then c :: cut (n, cs)
                  else (if n < 3 then c else #"0") :: cut (n + 1, cs)
          in
            case Real.fromString (String.implode (cut (0, String.explode s))) of
              SOME low => if Real.abs low > 1.5 * Real.abs r then SOME (2.0 * r) else SOME r
            | NONE => SOME r
          end

  (* Deterministic real formatting: Real.toString differs between MLton and
     Poly/ML (e.g. "30" vs "30.0"). Searches Real.fmt FIX(0), FIX(1), ... for
     the first fixed-decimal rendering that reparses to the same real
     (Real.fmt is byte-identical across both compilers); falls back to
     scientific notation past 15 fixed digits. *)
  fun fmtRealDet (r : real) : string =
    if Real.isNan r then "nan"
    else if Real.== (r, Real.posInf) then "inf"
    else if Real.== (r, Real.negInf) then "~inf"
    else
      let
        val neg = r < 0.0
        val a = Real.abs r
        fun tryDigits n =
          if n > 15 then NONE
          else
            let val s = Real.fmt (StringCvt.FIX (SOME n)) a
            in case realFromString s of
                   SOME a' => if Real.== (a', a) then SOME s else tryDigits (n + 1)
                 | NONE => tryDigits (n + 1)
            end
        val body =
          case tryDigits 0 of
              SOME s => s
            | NONE => Real.fmt (StringCvt.SCI (SOME 16)) a
      in if neg then "~" ^ body else body end

  datatype geometry =
      Point of pos
    | MultiPoint of pos list
    | LineString of pos list
    | MultiLineString of pos list list
    | Polygon of pos list list
    | MultiPolygon of pos list list list
    | GeometryCollection of geometry list

  datatype feature = Feature of
      { geometry : geometry option
      , properties : Json.json
      , id : string option }

  datatype t =
      Geometry of geometry
    | Feat of feature
    | FeatureCollection of feature list

  datatype 'a result = Ok of 'a | Err of string

  (* ======================================================================
   * Parser
   * ====================================================================== *)

  open Json

  (* Helper: look up a key in a JObj, returning the first match. *)
  fun lookup (kvs, key) =
      case List.find (fn (k, _) => k = key) kvs of
          SOME (_, v) => SOME v
        | NONE => NONE

  (* Parse a single position: a JSON array of numbers (>= 2 elements). *)
  fun parsePos v =
      case v of
          JArr xs =>
            let
              val coords = List.map parseNum xs
            in
              if List.length coords < 2
              then raise Fail "position must have at least 2 coordinates"
              else coords
            end
        | _ => raise Fail "position must be an array"

  (* Parse a number (JInt or JReal) as a real. `JInt` now carries an
     arbitrary-precision `IntInf.int` (= `LargeInt.int`), so we widen with
     `Real.fromLargeInt`, which never overflows -- unlike `Real.fromInt` on a
     fixed-width `int` (32-bit on MLton, 63-bit on Poly/ML). *)
  and parseNum v =
      case v of
          JInt n => Real.fromLargeInt n
        | JReal r => r
        | _ => raise Fail "expected a number"

  (* Parse a position list (for MultiPoint, LineString, ring). *)
  and parsePosList v =
      case v of
          JArr xs => List.map parsePos xs
        | _ => raise Fail "expected an array of positions"

  (* Parse a list of position lists (for MultiLineString, Polygon rings). *)
  and parsePosListList v =
      case v of
          JArr xs => List.map parsePosList xs
        | _ => raise Fail "expected an array of position arrays"

  (* Parse a list of lists of position lists (for MultiPolygon). *)
  and parsePosListListList v =
      case v of
          JArr xs => List.map parsePosListList xs
        | _ => raise Fail "expected an array of polygon arrays"

  (* Parse a geometry value, given its `type` string and the containing
     object (for extracting `coordinates` or `geometries`). *)
  and parseGeometry (typeStr, obj) =
      case typeStr of
          "Point" =>
            (case lookup (obj, "coordinates") of
                 SOME v => Point (parsePos v)
               | NONE => raise Fail "Point missing coordinates")
        | "MultiPoint" =>
            (case lookup (obj, "coordinates") of
                 SOME v => MultiPoint (parsePosList v)
               | NONE => raise Fail "MultiPoint missing coordinates")
        | "LineString" =>
            (case lookup (obj, "coordinates") of
                 SOME v => LineString (parsePosList v)
               | NONE => raise Fail "LineString missing coordinates")
        | "MultiLineString" =>
            (case lookup (obj, "coordinates") of
                 SOME v => MultiLineString (parsePosListList v)
               | NONE => raise Fail "MultiLineString missing coordinates")
        | "Polygon" =>
            (case lookup (obj, "coordinates") of
                 SOME v => Polygon (parsePosListList v)
               | NONE => raise Fail "Polygon missing coordinates")
        | "MultiPolygon" =>
            (case lookup (obj, "coordinates") of
                 SOME v => MultiPolygon (parsePosListListList v)
               | NONE => raise Fail "MultiPolygon missing coordinates")
        | "GeometryCollection" =>
            (case lookup (obj, "geometries") of
                 SOME (JArr gs) =>
                   GeometryCollection (List.map parseGeometryValue gs)
               | _ => raise Fail "GeometryCollection missing geometries")
        | _ => raise Fail ("unknown geometry type: " ^ typeStr)

  (* Parse a geometry from a JSON object. *)
  and parseGeometryValue v =
      case v of
          JObj kvs =>
            (case lookup (kvs, "type") of
                 SOME (JStr s) => parseGeometry (s, kvs)
               | _ => raise Fail "geometry missing type")
        | _ => raise Fail "geometry must be an object"

  (* Numeric ids are kept as text. SML prints a minus sign as `~`; write the
     JSON `-` instead, so that -7 becomes "-7" and not "~7". *)
  and jsonMinus s = String.map (fn #"~" => #"-" | c => c) s

  (* Parse a feature. *)
  and parseFeature v =
      case v of
          JObj kvs =>
            let
              val _ =
                  (case lookup (kvs, "type") of
                       SOME (JStr "Feature") => ()
                     | _ => raise Fail "feature type must be \"Feature\"")
              val geometry =
                  case lookup (kvs, "geometry") of
                      SOME JNull => NONE
                    | SOME g => SOME (parseGeometryValue g)
                    | NONE => raise Fail "feature missing geometry"
              val properties =
                  case lookup (kvs, "properties") of
                      SOME p => p
                    | NONE => raise Fail "feature missing properties"
              val id =
                  case lookup (kvs, "id") of
                      SOME (JStr s) => SOME s
                    (* `n` is now `IntInf.int` (arbitrary precision); stringify
                       with `IntInf.toString` so large integer ids never
                       overflow -- `Int.toString` would truncate/raise. *)
                    | SOME (JInt n) => SOME (jsonMinus (IntInf.toString n))
                    | SOME (JReal r) => SOME (jsonMinus (fmtRealDet r))
                    | SOME _ => raise Fail "feature id must be string or number"
                    | NONE => NONE
            in
              Feature
                { geometry = geometry, properties = properties, id = id }
            end
        | _ => raise Fail "feature must be an object"

  (* Parse a top-level GeoJSON value. *)
  and parseTop v =
      case v of
          JObj kvs =>
            (case lookup (kvs, "type") of
                 SOME (JStr "Feature") =>
                   Ok (Feat (parseFeature v))
               | SOME (JStr "FeatureCollection") =>
                   let
                     val features =
                         case lookup (kvs, "features") of
                             SOME (JArr fs) => List.map parseFeature fs
                           | _ => raise Fail "FeatureCollection missing features"
                   in
                     Ok (FeatureCollection features)
                   end
               | SOME (JStr s) =>
                   Ok (Geometry (parseGeometryValue v))
               | _ => raise Fail "top-level value missing type")
        | _ => raise Fail "GeoJSON must be an object"

  fun fromJson v = parseTop v handle Fail msg => Err msg

  (* ======================================================================
   * Serializer
   * ====================================================================== *)

  (* Render a real as JSON. We keep reals as JReal to preserve round-trip
     fidelity (a JSON `102.0` parses to JReal and must serialize back to
     JReal). Integers embedded in GeoJSON are rare; if a caller builds a
     geometry with integer-valued reals, they still serialize as JReal. *)
  fun realToJson r = JReal r

  fun posToJson xs = JArr (List.map realToJson xs)
  fun posListToJson xss = JArr (List.map posToJson xss)
  fun posListListToJson xsss = JArr (List.map posListToJson xsss)
  fun posListListListToJson xssss =
      JArr (List.map posListListToJson xssss)

  fun geometryToJson g =
      case g of
          Point p =>
            JObj [("type", JStr "Point"), ("coordinates", posToJson p)]
        | MultiPoint ps =>
            JObj [("type", JStr "MultiPoint"), ("coordinates", posListToJson ps)]
        | LineString ps =>
            JObj [("type", JStr "LineString"), ("coordinates", posListToJson ps)]
        | MultiLineString pss =>
            JObj [("type", JStr "MultiLineString"),
                  ("coordinates", posListListToJson pss)]
        | Polygon rings =>
            JObj [("type", JStr "Polygon"),
                  ("coordinates", posListListToJson rings)]
        | MultiPolygon polygons =>
            JObj [("type", JStr "MultiPolygon"),
                  ("coordinates", posListListListToJson polygons)]
        | GeometryCollection gs =>
            JObj [("type", JStr "GeometryCollection"),
                  ("geometries", JArr (List.map geometryToJson gs))]

  fun geometryOptToJson NONE = JNull
    | geometryOptToJson (SOME g) = geometryToJson g

  fun featureToJson (Feature {geometry, properties, id}) =
      let
        val idMember =
            case id of
                SOME s => [("id", JStr s)]
              | NONE => []
      in
        JObj ([("type", JStr "Feature"),
               ("geometry", geometryOptToJson geometry),
               ("properties", properties)] @ idMember)
      end

  fun toJson t =
      case t of
          Geometry g => geometryToJson g
        | Feat f => featureToJson f
        | FeatureCollection fs =>
            JObj [("type", JStr "FeatureCollection"),
                  ("features", JArr (List.map featureToJson fs))]

  (* ======================================================================
   * Bounding box
   * ====================================================================== *)

  (* Collect all positions in a geometry, then compute min/max of lon/lat. *)
  fun positions (g : geometry) : pos list =
      case g of
          Point p => [p]
        | MultiPoint ps => ps
        | LineString ps => ps
        | MultiLineString pss => List.concat pss
        | Polygon rings => List.concat rings
        | MultiPolygon polygons =>
            List.concat (List.map List.concat polygons)
        | GeometryCollection gs =>
            List.concat (List.map positions gs)

  (* A geometry with no positions, or a position too short to have a lon and a lat, has no
     answer: `Err` says which. *)
  fun box g =
      let
        fun grow (lon :: lat :: _, (minLon, minLat, maxLon, maxLat)) =
              (Real.min (lon, minLon), Real.min (lat, minLat),
               Real.max (lon, maxLon), Real.max (lat, maxLat))
          | grow (_, b) = b
        fun short (_ :: _ :: _) = false
          | short _ = true
        val ps = positions g
      in
        if List.exists short ps
        then Err "bbox: position has fewer than 2 coordinates"
        else
          case ps of
              (lon :: lat :: _) :: rest =>
                Ok (List.foldl grow (lon, lat, lon, lat) rest)
            | _ => Err "bbox: empty geometry"
      end

  fun bboxOpt g = case box g of Ok b => SOME b | Err _ => NONE

  fun bbox g = case box g of Ok b => b | Err msg => raise Fail msg

  (* ======================================================================
   * Additions. Nothing above this line is changed, and nothing below is
   * called from above: `fromJson`, `toJson`, `bbox` and `bboxOpt` run the
   * code they always ran.
   * ====================================================================== *)

  (* ---- list helpers, all iterative ---- *)

  fun mapTR f xs = List.rev (List.foldl (fn (x, a) => f x :: a) [] xs)

  (* `f (i, x)` for each element with its index. *)
  fun mapI f xs =
      let
        fun go (_, [], acc) = List.rev acc
          | go (i, x :: rest, acc) = go (i + 1, rest, f (i, x) :: acc)
      in go (0, xs, []) end

  (* Left fold that also passes the index. *)
  fun foldI f z xs =
      #2 (List.foldl (fn (x, (i, a)) => (i + 1, f (i, x, a))) (0, z) xs)

  fun allEq e ([], []) = true
    | allEq e (x :: xs, y :: ys) = e (x, y) andalso allEq e (xs, ys)
    | allEq _ _ = false

  (* ======================================================================
   * Traversal
   * ====================================================================== *)

  fun geometryType g =
      case g of
          Point _ => "Point"
        | MultiPoint _ => "MultiPoint"
        | LineString _ => "LineString"
        | MultiLineString _ => "MultiLineString"
        | Polygon _ => "Polygon"
        | MultiPolygon _ => "MultiPolygon"
        | GeometryCollection _ => "GeometryCollection"

  fun foldPositions f z g =
      let
        fun ps (xs, a) = List.foldl f a xs
        fun pss (xss, a) = List.foldl ps a xss
        fun go (g, a) =
            case g of
                Point p => f (p, a)
              | MultiPoint xs => ps (xs, a)
              | LineString xs => ps (xs, a)
              | MultiLineString xss => pss (xss, a)
              | Polygon xss => pss (xss, a)
              | MultiPolygon xsss => List.foldl pss a xsss
              | GeometryCollection gs => List.foldl go a gs
      in go (g, z) end

  fun positions g = List.rev (foldPositions (op ::) [] g)

  fun mapPositions f g =
      let
        fun ps xs = mapTR f xs
        fun pss xss = mapTR ps xss
        fun go g =
            case g of
                Point p => Point (f p)
              | MultiPoint xs => MultiPoint (ps xs)
              | LineString xs => LineString (ps xs)
              | MultiLineString xss => MultiLineString (pss xss)
              | Polygon xss => Polygon (pss xss)
              | MultiPolygon xsss => MultiPolygon (mapTR pss xsss)
              | GeometryCollection gs => GeometryCollection (mapTR go gs)
      in go g end

  fun mapGeometry f t =
      let
        fun feat (Feature {geometry, properties, id}) =
            Feature { geometry = Option.map f geometry
                    , properties = properties, id = id }
      in
        case t of
            Geometry g => Geometry (f g)
          | Feat ft => Feat (feat ft)
          | FeatureCollection fs => FeatureCollection (mapTR feat fs)
      end

  (* ======================================================================
   * Equality
   * ====================================================================== *)

  fun eqPos (p : pos, q : pos) = allEq Real.== (p, q)

  fun eqGeometry (a, b) =
      case (a, b) of
          (Point p, Point q) => eqPos (p, q)
        | (MultiPoint p, MultiPoint q) => allEq eqPos (p, q)
        | (LineString p, LineString q) => allEq eqPos (p, q)
        | (MultiLineString p, MultiLineString q) => allEq (allEq eqPos) (p, q)
        | (Polygon p, Polygon q) => allEq (allEq eqPos) (p, q)
        | (MultiPolygon p, MultiPolygon q) =>
            allEq (allEq (allEq eqPos)) (p, q)
        | (GeometryCollection p, GeometryCollection q) =>
            allEq eqGeometry (p, q)
        | _ => false

  fun eqJson (a, b) =
      case (a, b) of
          (JNull, JNull) => true
        | (JBool x, JBool y) => x = y
        | (JInt x, JInt y) => x = y
        | (JReal x, JReal y) => Real.== (x, y)
        | (JStr x, JStr y) => x = y
        | (JArr xs, JArr ys) => allEq eqJson (xs, ys)
        | (JObj xs, JObj ys) =>
            allEq (fn ((k, v), (l, w)) => k = l andalso eqJson (v, w)) (xs, ys)
        | _ => false

  fun eqFeature (Feature a, Feature b) =
      #id a = #id b
      andalso (case (#geometry a, #geometry b) of
                   (NONE, NONE) => true
                 | (SOME g, SOME h) => eqGeometry (g, h)
                 | _ => false)
      andalso eqJson (#properties a, #properties b)

  fun eq (a, b) =
      case (a, b) of
          (Geometry g, Geometry h) => eqGeometry (g, h)
        | (Feat f, Feat g) => eqFeature (f, g)
        | (FeatureCollection fs, FeatureCollection gs) =>
            allEq eqFeature (fs, gs)
        | _ => false

  (* ======================================================================
   * Bounding boxes
   * ====================================================================== *)

  (* One step of the running box: (a short position was seen, a box exists,
     minLon, minLat, maxLon, maxLat). The first position seeds the box and
     later ones are merged with Real.min / Real.max in the argument order
     `bboxOpt` uses, so the two agree on every input. *)
  fun boxStep (lon :: lat :: _, (bad, false, _, _, _, _)) =
        (bad, true, lon, lat, lon : real, lat : real)
    | boxStep (lon :: lat :: _, (bad, true, a, b, c, d)) =
        (bad, true, Real.min (lon, a), Real.min (lat, b),
         Real.max (lon, c), Real.max (lat, d))
    | boxStep (_, (_, have, a, b, c, d)) = (true, have, a, b, c, d)

  val boxStart = (false, false, 0.0, 0.0, 0.0, 0.0)

  fun boxDone (bad, have, a, b, c, d) =
      if bad orelse not have then NONE else SOME (a, b, c, d)

  fun bboxOf t =
      let
        fun geom (g, st) = foldPositions boxStep st g
        fun feat (Feature {geometry = SOME g, ...}, st) = geom (g, st)
          | feat (_, st) = st
      in
        boxDone (case t of
                     Geometry g => geom (g, boxStart)
                   | Feat f => feat (f, boxStart)
                   | FeatureCollection fs => List.foldl feat boxStart fs)
      end

  fun bbox3 g =
      let
        fun step (x :: y :: z :: _, (bad, false, _)) =
              (bad, true, (x, y, z, x : real, y : real, z : real))
          | step (x :: y :: z :: _, (bad, true, (a, b, c, d, e, f))) =
              (bad, true, (Real.min (x, a), Real.min (y, b), Real.min (z, c),
                           Real.max (x, d), Real.max (y, e), Real.max (z, f)))
          | step (_, (_, have, box)) = (true, have, box)
      in
        case foldPositions step (false, false, (0.0, 0.0, 0.0, 0.0, 0.0, 0.0)) g of
            (false, true, (a, b, c, d, e, f)) => SOME [a, b, c, d, e, f]
          | _ => NONE
      end

  (* Bottom-up merge sort of reals, ascending; iterative. *)
  fun sortReals (xs : real list) : real list =
      let
        fun merge (xs, ys) =
            let
              fun go ([], ys, acc) = List.revAppend (acc, ys)
                | go (xs, [], acc) = List.revAppend (acc, xs)
                | go (xs as x :: xt, ys as y :: yt, acc) =
                    if y < x then go (xs, yt, y :: acc)
                    else go (xt, ys, x :: acc)
            in go (xs, ys, []) end
        fun pairs ([], acc) = List.rev acc
          | pairs ([x], acc) = List.rev (x :: acc)
          | pairs (a :: b :: rest, acc) = pairs (rest, merge (a, b) :: acc)
        fun loop [] = []
          | loop [x] = x
          | loop xss = loop (pairs (xss, []))
      in
        loop (List.foldl (fn (x, a) => [x] :: a) [] xs)
      end

  fun bboxWrapped g =
      let
        (* (bad, longitudes, box state for the latitudes) *)
        fun step (p as lon :: _ :: _, (bad, lons, st)) =
              (bad orelse Real.isNan lon orelse lon < ~180.0 orelse lon > 180.0,
               lon :: lons, boxStep (p, st))
          | step (_, (_, lons, st)) = (true, lons, st)
        val (bad, lons, st) = foldPositions step (false, [], boxStart) g
      in
        if bad then NONE
        else
          case (sortReals lons, boxDone st) of
              (first :: rest, SOME (_, south, _, north)) =>
                let
                  (* widest gap between neighbours: (width, lower, upper) *)
                  fun scan (prev, [], best) = (prev, best)
                    | scan (prev, x :: xs, best as (w, _, _)) =
                        scan (x, xs, if x - prev > w then (x - prev, prev, x)
                                     else best)
                  val (last, (w, lower, upper)) =
                      scan (first, rest, (0.0, first, first))
                  val acrossAntimeridian = (first + 360.0) - last
                in
                  if w > acrossAntimeridian
                  then SOME (upper, south, lower, north)
                  else SOME (first, south, last, north)
                end
            | _ => NONE
      end

  fun bboxToJson (a, b, c, d) = JArr [JReal a, JReal b, JReal c, JReal d]

  (* ======================================================================
   * Parser with located errors
   * ====================================================================== *)

  type pathError = {path : string, msg : string}
  datatype 'a resultE = OkE of 'a | ErrE of pathError

  fun pathErrorToString ({path, msg} : pathError) =
      if path = "" then msg else path ^ ": " ^ msg

  (* A path is kept innermost segment first while parsing and only turned
     into text when an error is reported. *)
  datatype seg = SK of string | SI of int

  (* The keys are the member names of RFC 7946, none of which holds a "~"
     or a "/", so RFC 6901 needs no escaping here. *)
  fun segString (SI i) = Int.toString i
    | segString (SK k) = k

  fun pathString rsegs =
      String.concat (List.foldl (fn (s, a) => "/" :: segString s :: a) [] rsegs)

  exception Located of seg list * string

  fun numE (path, v) =
      case v of
          JInt n => Real.fromLargeInt n
        | JReal r => r
        | _ => raise Located (path, "expected a number")

  fun posE (path, v) =
      case v of
          JArr xs =>
            let val coords = mapI (fn (i, x) => numE (SI i :: path, x)) xs
            in
              case coords of
                  _ :: _ :: _ => coords
                | _ => raise Located (path, "position must have at least 2 coordinates")
            end
        | _ => raise Located (path, "position must be an array")

  fun posListE (path, v) =
      case v of
          JArr xs => mapI (fn (i, x) => posE (SI i :: path, x)) xs
        | _ => raise Located (path, "expected an array of positions")

  fun posListListE (path, v) =
      case v of
          JArr xs => mapI (fn (i, x) => posListE (SI i :: path, x)) xs
        | _ => raise Located (path, "expected an array of position arrays")

  fun posListListListE (path, v) =
      case v of
          JArr xs => mapI (fn (i, x) => posListListE (SI i :: path, x)) xs
        | _ => raise Located (path, "expected an array of polygon arrays")

  fun geometryE (path, typeStr, obj) =
      let
        fun coords (name, parse, wrap) =
            case lookup (obj, "coordinates") of
                SOME v => wrap (parse (SK "coordinates" :: path, v))
              | NONE => raise Located (path, name ^ " missing coordinates")
      in
        case typeStr of
            "Point" => coords (typeStr, posE, Point)
          | "MultiPoint" => coords (typeStr, posListE, MultiPoint)
          | "LineString" => coords (typeStr, posListE, LineString)
          | "MultiLineString" => coords (typeStr, posListListE, MultiLineString)
          | "Polygon" => coords (typeStr, posListListE, Polygon)
          | "MultiPolygon" => coords (typeStr, posListListListE, MultiPolygon)
          | "GeometryCollection" =>
              (case lookup (obj, "geometries") of
                   SOME (JArr gs) =>
                     GeometryCollection
                       (mapI (fn (i, g) =>
                                 geometryValueE (SI i :: SK "geometries" :: path, g))
                             gs)
                 | SOME _ =>
                     raise Located (SK "geometries" :: path,
                                    "geometries must be an array")
                 | NONE =>
                     raise Located (path, "GeometryCollection missing geometries"))
          | _ => raise Located (SK "type" :: path,
                                "unknown geometry type: " ^ typeStr)
      end

  and geometryValueE (path, v) =
      case v of
          JObj kvs =>
            (case lookup (kvs, "type") of
                 SOME (JStr s) => geometryE (path, s, kvs)
               | SOME _ => raise Located (SK "type" :: path, "type must be a string")
               | NONE => raise Located (path, "geometry missing type"))
        | _ => raise Located (path, "geometry must be an object")

  fun featureE (path, v) =
      case v of
          JObj kvs =>
            let
              val () =
                  case lookup (kvs, "type") of
                      SOME (JStr "Feature") => ()
                    | SOME _ => raise Located (SK "type" :: path,
                                               "feature type must be \"Feature\"")
                    | NONE => raise Located (path, "feature type must be \"Feature\"")
              val geometry =
                  case lookup (kvs, "geometry") of
                      SOME JNull => NONE
                    | SOME g => SOME (geometryValueE (SK "geometry" :: path, g))
                    | NONE => raise Located (path, "feature missing geometry")
              val properties =
                  case lookup (kvs, "properties") of
                      SOME p => p
                    | NONE => raise Located (path, "feature missing properties")
              val id =
                  case lookup (kvs, "id") of
                      SOME (JStr s) => SOME s
                    | SOME (JInt n) => SOME (jsonMinus (IntInf.toString n))
                    | SOME (JReal r) => SOME (jsonMinus (fmtRealDet r))
                    | SOME _ => raise Located (SK "id" :: path,
                                               "feature id must be string or number")
                    | NONE => NONE
            in
              Feature {geometry = geometry, properties = properties, id = id}
            end
        | _ => raise Located (path, "feature must be an object")

  fun topE v =
      case v of
          JObj kvs =>
            (case lookup (kvs, "type") of
                 SOME (JStr "Feature") => Feat (featureE ([], v))
               | SOME (JStr "FeatureCollection") =>
                   (case lookup (kvs, "features") of
                        SOME (JArr fs) =>
                          FeatureCollection
                            (mapI (fn (i, f) => featureE ([SI i, SK "features"], f)) fs)
                      | SOME _ => raise Located ([SK "features"],
                                                 "features must be an array")
                      | NONE => raise Located ([], "FeatureCollection missing features"))
               | SOME (JStr _) => Geometry (geometryValueE ([], v))
               | SOME _ => raise Located ([SK "type"], "type must be a string")
               | NONE => raise Located ([], "top-level value missing type"))
        | _ => raise Located ([], "GeoJSON must be an object")

  fun fromJsonE v =
      OkE (topE v)
      handle Located (rsegs, msg) => ErrE {path = pathString rsegs, msg = msg}

  fun fromStringE s =
      (case Json.parseJson s of
           CharParsec.Ok v => fromJsonE v
         | CharParsec.Err e => ErrE {path = "", msg = CharParsec.errorToString e})
      handle Located (rsegs, msg) => ErrE {path = pathString rsegs, msg = msg}
           | e => if General.exnName e = "Interrupt" then raise e   (* Poly/ML *)
                  else ErrE {path = "", msg = "JSON parse failed: " ^ General.exnName e}

  fun fromString s =
      case fromStringE s of
          OkE t => Ok t
        | ErrE e => Err (pathErrorToString e)

  (* ======================================================================
   * Numbers as text
   * ====================================================================== *)

  val iTwo : IntInf.int = 2
  val iTen : IntInf.int = 10
  fun pow2 (k : int) : IntInf.int = IntInf.pow (iTwo, k)
  fun pow10 (k : int) : IntInf.int = IntInf.pow (iTen, k)
  val hiddenBit : IntInf.int = pow2 52
  val two26 = 67108864.0
  val two27 = 134217728.0

  (* A finite positive double as the exact pair (f, e) with value f * 2^e,
     the way IEEE 754 stores it: 2^52 <= f < 2^53 for a normal number, and
     e = ~1074 with a smaller f for a subnormal one. *)
  fun decompose (a : real) : IntInf.int * int =
      let
        val {man, exp} = Real.toManExp a
        (* man * 2^53 is a whole number below 2^53. It is converted in two
           halves of at most 27 bits: Real.toLargeInt TO_NEAREST on Poly/ML
           5.9.2 (arm64) is off by one for odd numbers above 2^52. *)
        val hi = Real.realFloor (man * two27)
        val lo = (man * two27 - hi) * two26
        val f = Real.toLargeInt IEEEReal.TO_ZERO hi * pow2 26
                + Real.toLargeInt IEEEReal.TO_ZERO lo
        val e = exp - 53
      in
        if e >= ~1074 then (f, e) else (f div pow2 (~1074 - e), ~1074)
      end

  (* R. G. Burger and R. K. Dybvig, "Printing Floating-Point Numbers Quickly
     and Accurately", PLDI 1996: the free-format algorithm of section 3,
     with the unbiased (round-to-even) reader of section 3.1, in exact
     integer arithmetic. Returns the digits d1..dn and k such that
     0.d1..dn * 10^k is the shortest decimal that reads back as `a`. *)
  fun shortestDigits (a : real) : int list * int =
      let
        val (f, e) = decompose a
        val even = f mod iTwo = 0
        (* a power of two: the gap below is half the gap above *)
        val edge = f = hiddenBit andalso e > ~1074
        val (r, s, mp, mm) =
            if e >= 0 then
              let val be = pow2 e
              in
                if edge then (f * be * 4, 4 : IntInf.int, be * 2, be)
                else (f * be * 2, 2, be, be)
              end
            else if edge then (f * 4, pow2 (1 - e) * 2, 2, 1)
            else (f * 2, pow2 (~e) * 2, 1, 1)
        fun tooBig (r, mp, s) = if even then r + mp >= s else r + mp > s
        (* first guess at k from the binary exponent; the loops correct it *)
        val est = ((e + 52) * 30103) div 100000
        val (r, s, mp, mm) =
            if est >= 0 then (r, s * pow10 est, mp, mm)
            else let val p = pow10 (~est) in (r * p, s, mp * p, mm * p) end
        fun up (r, s, mp, mm, k) =
            if tooBig (r, mp, s) then up (r, s * 10, mp, mm, k + 1)
            else (r, s, mp, mm, k)
        fun down (r, s, mp, mm, k) =
            if tooBig (r * 10, mp * 10, s) then (r, s, mp, mm, k)
            else down (r * 10, s, mp * 10, mm * 10, k - 1)
        val (r, s, mp, mm, k) = down (up (r, s, mp, mm, est))
        fun gen (r, mp, mm, acc) =
            let
              val (d, r) = IntInf.divMod (r * 10, s)
              val mp = mp * 10
              val mm = mm * 10
              val low = if even then r <= mm else r < mm
              val high = if even then r + mp >= s else r + mp > s
              val d = IntInf.toInt d
            in
              if not low andalso not high then gen (r, mp, mm, d :: acc)
              else
                List.rev ((if low andalso not high then d
                           else if high andalso not low then d + 1
                           else if r * 2 < s then d
                           else d + 1) :: acc)
            end
      in
        (gen (r, mp, mm, []), k)
      end

  fun zeros n = CharVector.tabulate (if n < 0 then 0 else n, fn _ => #"0")

  fun realToString (r : real) : string =
      if not (Real.isFinite r) then "null"
      else if Real.== (r, 0.0) then (if Real.signBit r then "-0.0" else "0.0")
      else
        let
          val (ds, k) = shortestDigits (Real.abs r)
          val n = List.length ds
          val dstr = String.implode (List.map (fn d => Char.chr (48 + d)) ds)
          val x = k - 1     (* exponent in scientific notation *)
          val body =
              if x >= 0 andalso x < 21 then
                (if n <= k then dstr ^ zeros (k - n) ^ ".0"
                 else String.substring (dstr, 0, k) ^ "."
                      ^ String.extract (dstr, k, NONE))
              else if x < 0 andalso x >= ~7 then "0." ^ zeros (~k) ^ dstr
              else
                (if n = 1 then dstr
                 else String.substring (dstr, 0, 1) ^ "."
                      ^ String.extract (dstr, 1, NONE))
                ^ "e"
                ^ (if x < 0 then "-" ^ Int.toString (~x) else Int.toString x)
        in
          if Real.signBit r then "-" ^ body else body
        end

  fun realToFixed (n : int) (r : real) : string =
      if not (Real.isFinite r) then "null"
      else
        let
          val n = if n < 0 then 0 else n
          val a = Real.abs r
          (* q = |r| * 10^n rounded to an integer, ties to even *)
          val q : IntInf.int =
              if Real.== (a, 0.0) then 0
              else
                let
                  val (f, e) = decompose a
                  val num = f * pow10 n
                in
                  if e >= 0 then num * pow2 e
                  else
                    let
                      val den = pow2 (~e)
                      val (q, rem) = IntInf.divMod (num, den)
                      val twice = rem * 2
                    in
                      if twice > den orelse (twice = den andalso q mod 2 = 1)
                      then q + 1 else q
                    end
                end
          val s = IntInf.toString q
          val s = if String.size s <= n then zeros (n + 1 - String.size s) ^ s else s
          val cut = String.size s - n
          val ip = String.substring (s, 0, cut)
          val body =
              if n = 0 then ip
              else
                let
                  val fp = String.extract (s, cut, NONE)
                  fun last i =
                      if i > 0 andalso String.sub (fp, i) = #"0" then last (i - 1)
                      else i
                in
                  ip ^ "." ^ String.substring (fp, 0, last (String.size fp - 1) + 1)
                end
        in
          if Real.signBit r andalso q > 0 then "-" ^ body else body
        end

  (* ======================================================================
   * JSON text. Output is gathered as a reversed list of pieces and joined
   * once, so writing is linear in the size of the value.
   * ====================================================================== *)

  fun needsEscape c = c = #"\"" orelse c = #"\\" orelse Char.ord c < 32

  fun escapeChar c =
      case c of
          #"\"" => "\\\""
        | #"\\" => "\\\\"
        | #"\n" => "\\n"
        | #"\r" => "\\r"
        | #"\t" => "\\t"
        | #"\b" => "\\b"
        | #"\f" => "\\f"
        | _ =>
            if Char.ord c < 32
            then "\\u00" ^ StringCvt.padLeft #"0" 2
                             (String.map Char.toLower (Int.fmt StringCvt.HEX (Char.ord c)))
            else String.str c

  fun emitStr (s, acc) =
      "\"" :: (if CharVector.exists needsEscape s
               then String.translate escapeChar s else s) :: "\"" :: acc

  fun intString (n : IntInf.int) =
      if n < 0 then "-" ^ IntInf.toString (~n) else IntInf.toString n

  (* `fr` formats the reals. *)
  fun emitJson (fr : real -> string) =
      let
        fun go (j, acc) =
            case j of
                JNull => "null" :: acc
              | JBool true => "true" :: acc
              | JBool false => "false" :: acc
              | JInt n => intString n :: acc
              | JReal r => fr r :: acc
              | JStr s => emitStr (s, acc)
              | JArr [] => "[]" :: acc
              | JArr (x :: xs) =>
                  "]" :: List.foldl (fn (y, a) => go (y, "," :: a))
                                    (go (x, "[" :: acc)) xs
              | JObj [] => "{}" :: acc
              | JObj (m :: ms) =>
                  "}" :: List.foldl (fn (m, a) => member (m, "," :: a))
                                    (member (m, "{" :: acc)) ms
        and member ((k, v), acc) = go (v, ":" :: emitStr (k, acc))
      in go end

  fun isNumber (JInt _) = true
    | isNumber (JReal _) = true
    | isNumber _ = false

  fun emitIndented (step : string, fr : real -> string) =
      let
        val flat = emitJson fr
        fun go (ind, j, acc) =
            case j of
                JArr (x :: xs) =>
                  if List.all isNumber (x :: xs) then
                    "]" :: List.foldl (fn (y, a) => flat (y, ", " :: a))
                                      (flat (x, "[" :: acc)) xs
                  else
                    let
                      val ind' = ind ^ step
                      val sep = ",\n" ^ ind'
                    in
                      "]" :: ind :: "\n"
                      :: List.foldl (fn (y, a) => go (ind', y, sep :: a))
                                    (go (ind', x, ind' :: "[\n" :: acc)) xs
                    end
              | JObj (m :: ms) =>
                  let
                    val ind' = ind ^ step
                    val sep = ",\n" ^ ind'
                    fun member ((k, v), a) = go (ind', v, ": " :: emitStr (k, a))
                  in
                    "}" :: ind :: "\n"
                    :: List.foldl (fn (m, a) => member (m, sep :: a))
                                  (member (m, ind' :: "{\n" :: acc)) ms
                  end
              | _ => flat (j, acc)
      in go end

  fun finish acc = String.concat (List.rev acc)

  fun jsonToString j = finish (emitJson realToString (j, []))

  fun jsonToStringIndent n j =
      finish (emitIndented (CharVector.tabulate (if n < 0 then 0 else n, fn _ => #" "),
                            realToString)
                           ("", j, []))

  fun toString t = jsonToString (toJson t)
  fun toStringIndent n t = jsonToStringIndent n (toJson t)

  fun toStringPrec n t =
      let
        val fixed = emitJson (realToFixed n)
        val full = emitJson realToString
        (* a geometry's JSON holds no reals other than coordinates *)
        fun geom (g, acc) = fixed (geometryToJson g, acc)
        fun feat (Feature {geometry, properties, id}, acc) =
            let
              val acc = "{\"type\":\"Feature\",\"geometry\":" :: acc
              val acc = case geometry of
                            NONE => "null" :: acc
                          | SOME g => geom (g, acc)
              val acc = full (properties, ",\"properties\":" :: acc)
              val acc = case id of
                            NONE => acc
                          | SOME s => emitStr (s, ",\"id\":" :: acc)
            in "}" :: acc end
        val head = "{\"type\":\"FeatureCollection\",\"features\":["
      in
        finish (case t of
                    Geometry g => geom (g, [])
                  | Feat f => feat (f, [])
                  | FeatureCollection [] => ["]}", head]
                  | FeatureCollection (f :: fs) =>
                      "]}" :: List.foldl (fn (f, a) => feat (f, "," :: a))
                                         (feat (f, [head])) fs)
      end

  (* ======================================================================
   * Feature ids
   * ====================================================================== *)

  datatype id = IdStr of string | IdInt of IntInf.int | IdReal of real

  fun idToString (IdStr s) = s
    | idToString (IdInt n) = jsonMinus (IntInf.toString n)
    | idToString (IdReal r) = jsonMinus (fmtRealDet r)

  (* ======================================================================
   * Validation
   * ====================================================================== *)

  datatype issue =
      PositionTooShort of int
    | PositionTooLong of int
    | NonFinite of int
    | LonOutOfRange of real
    | LatOutOfRange of real
    | LineTooShort of int
    | RingTooShort of int
    | RingNotClosed
    | ExteriorClockwise
    | HoleCounterClockwise
    | NestedCollection
    | CollectionTooDeep
    | PropertiesNotObject
    | BboxWrongLength of int
    | MemberNotAllowed of string

  fun issueToString i =
      case i of
          PositionTooShort n =>
            "position has " ^ Int.toString n ^ " numbers, fewer than 2"
        | PositionTooLong n =>
            "position has " ^ Int.toString n ^ " numbers, more than 3"
        | NonFinite k =>
            "coordinate " ^ Int.toString k ^ " is not a finite number"
        | LonOutOfRange r =>
            "longitude " ^ realToString r ^ " is outside -180..180"
        | LatOutOfRange r =>
            "latitude " ^ realToString r ^ " is outside -90..90"
        | LineTooShort n =>
            "LineString has " ^ Int.toString n ^ " positions, fewer than 2"
        | RingTooShort n =>
            "ring has " ^ Int.toString n ^ " positions, fewer than 4"
        | RingNotClosed => "ring is not closed"
        | ExteriorClockwise => "exterior ring is clockwise"
        | HoleCounterClockwise => "interior ring is counter-clockwise"
        | NestedCollection => "GeometryCollection nested in a GeometryCollection"
        | CollectionTooDeep =>
            "GeometryCollection inside 16 others; its contents were not checked"
        | PropertiesNotObject => "properties is neither an object nor null"
        | BboxWrongLength n =>
            "bbox has " ^ Int.toString n ^ " numbers, not 4 or 6"
        | MemberNotAllowed k => "member \"" ^ k ^ "\" is not allowed here"

  (* ---- ring area ----
     A shoelace sum in doubles can have the wrong sign when the ring is small
     or thin next to its coordinates, so the area is a whole-number sum (each
     double is a whole number times a power of two) and only the sign takes a
     short cut through doubles, when an error bound proves it. *)

  (* The points of a ring in order; short positions are skipped. *)
  fun ringPoints (ring : pos list) : (real * real) list =
      List.rev (List.foldl (fn (x :: y :: _, a) => (x, y) :: a | (_, a) => a)
                           [] ring)

  fun finitePoint (x, y) = Real.isFinite x andalso Real.isFinite y

  (* A finite real as (m, k), standing for exactly m * 2^k. *)
  fun signedParts (a : real) : IntInf.int * int =
      if Real.== (a, 0.0) then (0, 971)
      else
        let val (f, k) = decompose (Real.abs a)
        in (if a < 0.0 then ~ f else f, k) end

  (* Twice the signed area of finite points, closing edge included: the pair
     (n, e) stands for exactly n * 2^e. Mantissas are multiplied before they
     are shifted into place, so no product is wider than 106 bits. *)
  fun twiceArea [] : IntInf.int * int = (0, 0)
    | twiceArea pts =
      let
        val parts = List.rev (List.foldl (fn ((x, y), a) => (signedParts x, signedParts y) :: a)
                                         [] pts)
        val low = List.foldl (fn (((_, j), (_, k)), e) => Int.min (Int.min (j, k), e))
                             971 parts
        val e = 2 * low
        fun times ((m : IntInf.int, j), (n, k)) =
            IntInf.<< (m * n, Word.fromInt (j + k - e))
        fun cross ((x1, y1), (x2, y2)) : IntInf.int = times (x1, y2) - times (x2, y1)
        val first = List.hd parts
        val (last, s) =
            List.foldl (fn (p, (q, s)) => (p, s + cross (q, p)))
                       (first, 0) (List.tl parts)
      in
        (s + cross (last, first), e)
      end

  (* n * 2^e rounded to the nearest double, ties to even. *)
  fun scaledToReal (n : IntInf.int, e : int) : real =
      if n = 0 then 0.0
      else
        let
          val a = IntInf.abs n
          (* exponent of the last bit that the result can hold *)
          val q = Int.max (e + IntInf.log2 a - 52, ~1074)
          val m =
              if q <= e then IntInf.<< (a, Word.fromInt (e - q))
              else
                let
                  val drop = Word.fromInt (q - e)
                  val m = IntInf.~>> (a, drop)
                  val twice = 2 * (a - IntInf.<< (m, drop))
                  val unit = IntInf.<< (1, drop)
                in
                  if twice > unit orelse (twice = unit andalso m mod 2 = 1)
                  then m + 1 else m
                end
          val r = if q > 971 orelse (q = 971 andalso m >= 2 * hiddenBit)
                  then Real.posInf
                  else Real.fromManExp {man = Real.fromLargeInt m, exp = q}
        in if n < 0 then ~ r else r end

  fun signedArea ring =
      let val pts = ringPoints ring
      in
        if List.all finitePoint pts
        then let val (n, e) = twiceArea pts in scaledToReal (n, e - 1) end
        else 0.0 / 0.0
      end

  (* The shoelace sum in doubles, relative to the first vertex: the number of
     terms, the sum, and the sum of the absolute products. *)
  fun roughArea ((x0 : real, y0 : real), rest) =
      let
        fun step ((x, y), (k, px, py, s, size)) =
            let
              val dx = x - x0
              val dy = y - y0
              val p = px * dy
              val q = dx * py
            in (k + 1, dx, dy, s + (p - q), size + (Real.abs p + Real.abs q)) end
        val (k, _, _, s, size) = List.foldl step (0, 0.0, 0.0, 0.0, 0.0) rest
      in (k, s, size) end

  (* The exact sign of a ring's area: 1 counter-clockwise, ~1 clockwise, 0
     for no area or a coordinate that is not finite. Each term of `roughArea`
     passes through at most k + 5 roundings, so its error is below
     (k + 6) * 2^-53 * size; the test asks for about four times that, and for
     a size at which underflow does not matter. *)
  fun ringSign ring : int =
      case ringPoints ring of
          [] => 0
        | pts as first :: rest =>
            let val (k, s, size) = roughArea (first, rest)
            in
              if Real.isFinite size andalso size > 1E~280
                 andalso Real.abs s > Real.fromInt (k + 10) * 4.5E~16 * size
              then (if s > 0.0 then 1 else ~1)
              else if List.all finitePoint pts
              then IntInf.sign (#1 (twiceArea pts))
              else 0
            end

  fun checkPos (path, p : pos, acc) =
      let
        val n = List.length p
        val acc = if n < 2 then (path, PositionTooShort n) :: acc
                  else if n > 3 then (path, PositionTooLong n) :: acc
                  else acc
        fun firstBad (_, []) = NONE
          | firstBad (i, x :: xs) =
              if Real.isFinite x then firstBad (i + 1, xs) else SOME i
        val acc = case firstBad (0, p) of
                      SOME i => (path, NonFinite i) :: acc
                    | NONE => acc
      in
        case p of
            lon :: lat :: _ =>
              let
                val acc =
                    if Real.isFinite lon andalso (lon < ~180.0 orelse lon > 180.0)
                    then (path, LonOutOfRange lon) :: acc else acc
              in
                if Real.isFinite lat andalso (lat < ~90.0 orelse lat > 90.0)
                then (path, LatOutOfRange lat) :: acc else acc
              end
          | _ => acc
      end

  fun checkPosList (path, ps, acc) =
      foldI (fn (i, p, a) => checkPos (SI i :: path, p, a)) acc ps

  fun checkLine (path, ps, acc) =
      let
        val n = List.length ps
        val acc = if n < 2 then (path, LineTooShort n) :: acc else acc
      in checkPosList (path, ps, acc) end

  fun checkRing (path, idx, ring, acc) =
      let
        val n = List.length ring
        val acc = if n < 4 then (path, RingTooShort n) :: acc else acc
        val closed =
            case ring of
                [] => true
              | first :: _ => eqPos (first, List.last ring)
        val acc = if n >= 2 andalso not closed
                  then (path, RingNotClosed) :: acc else acc
        fun sane (x :: y :: _) = Real.isFinite x andalso Real.isFinite y
          | sane _ = false
        val acc =
            if n >= 4 andalso closed andalso List.all sane ring then
              let val a = ringSign ring
              in
                if idx = 0 andalso a < 0 then (path, ExteriorClockwise) :: acc
                else if idx > 0 andalso a > 0
                then (path, HoleCounterClockwise) :: acc
                else acc
              end
            else acc
      in checkPosList (path, ring, acc) end

  fun checkPolygon (path, rings, acc) =
      foldI (fn (i, ring, a) => checkRing (SI i :: path, i, ring, a)) acc rings

  (* Every issue carries its whole path as text, so without a limit on depth
     the output could be quadratic in the size of the document. *)
  val maxDepth = 16

  (* `depth` is the number of GeometryCollections around `g`. *)
  fun checkGeom (path, depth, g, acc) =
      let val c = SK "coordinates" :: path
      in
        case g of
            Point p => checkPos (c, p, acc)
          | MultiPoint ps => checkPosList (c, ps, acc)
          | LineString ps => checkLine (c, ps, acc)
          | MultiLineString pss =>
              foldI (fn (i, ps, a) => checkLine (SI i :: c, ps, a)) acc pss
          | Polygon rings => checkPolygon (c, rings, acc)
          | MultiPolygon polys =>
              foldI (fn (i, rings, a) => checkPolygon (SI i :: c, rings, a)) acc polys
          | GeometryCollection gs =>
              if depth >= maxDepth then (path, CollectionTooDeep) :: acc
              else
                foldI (fn (i, g, a) =>
                          checkGeom (SI i :: SK "geometries" :: path, depth + 1, g, a))
                      (if depth > 0 then (path, NestedCollection) :: acc else acc)
                      gs
      end

  fun checkFeature (path, Feature {geometry, properties, ...}, acc) =
      let
        val acc = case geometry of
                      SOME g => checkGeom (SK "geometry" :: path, 0, g, acc)
                    | NONE => acc
      in
        case properties of
            JObj _ => acc
          | JNull => acc
          | _ => (SK "properties" :: path, PropertiesNotObject) :: acc
      end

  fun issuesDone racc =
      List.foldl (fn ((rsegs, i), a) => (pathString rsegs, i) :: a) [] racc

  fun validateGeometry g = issuesDone (checkGeom ([], 0, g, []))

  fun validate t =
      issuesDone
        (case t of
             Geometry g => checkGeom ([], 0, g, [])
           | Feat f => checkFeature ([], f, [])
           | FeatureCollection fs =>
               foldI (fn (i, f, a) => checkFeature ([SI i, SK "features"], f, a))
                     [] fs)

  fun rewindPolygon rings =
      List.rev
        (foldI (fn (i, ring, a) =>
                   let
                     val s = ringSign ring
                     val flip = if i = 0 then s < 0 else s > 0
                   in (if flip then List.rev ring else ring) :: a end)
               [] rings)

  fun rewind g =
      case g of
          Polygon rings => Polygon (rewindPolygon rings)
        | MultiPolygon polys => MultiPolygon (mapTR rewindPolygon polys)
        | GeometryCollection gs => GeometryCollection (mapTR rewind gs)
        | _ => g
end

(* The README and the header of geo.sig have always named these three
   structures; they are the one structure under other names. *)
structure GeoJsonParser = GeoJson
structure GeoJsonSerializer = GeoJson
structure GeoJsonBbox = GeoJson

(* GEO_DOC and GeoJsonDoc: a fuller tree over `GeoJson`. The signature
   lives in this file, not in geo.sig, because it mentions `GeoJson`.

   `GeoJson.fromJson` drops the `bbox` member (RFC 7946 section 5) and
   foreign members (section 6.1), and turns a numeric feature id into
   text. This tree keeps all three: every GeoJSON object carries an
   `extra`, and ids keep their JSON form. `strip` forgets the additions and
   gives the `GeoJson` value; `lift` goes the other way with empty extras.

   It is not a byte-for-byte or digit-for-digit copy. Coordinates and bbox
   numbers are doubles here as in `GeoJson`: a whole number above 2^53 or a
   decimal of more than about 17 digits is kept as a double near it, every
   such number is written with a fraction or an exponent (5 becomes 5.0),
   and one too large for a double becomes an infinity, which is written
   `null` and does not read back. Whole numbers in ids, properties and
   foreign members keep all their digits; reals there are doubles too.

   Members are written in a fixed order, not the source order: `type`,
   `bbox`, the members of the type (`coordinates` / `geometries` /
   `geometry`, `properties`, `id` / `features`), then the foreign members in
   source order. A member name that RFC 7946 defines for the object and
   that appears twice is read once (the first one), as `GeoJson.fromJson`
   reads it. *)
signature GEO_DOC =
sig
  type pos = real list

  (* `bbox` is the member's numbers, any count of them: `fromJson` does not
     check the length, `validate` does.
     `foreign` holds every member RFC 7946 does not define for the object. *)
  type extra = {bbox : real list option, foreign : (string * Json.json) list}

  val noExtra : extra

  datatype geometry = Geom of shape * extra
  and shape =
      Point of pos
    | MultiPoint of pos list
    | LineString of pos list
    | MultiLineString of pos list list
    | Polygon of pos list list
    | MultiPolygon of pos list list list
    | Collection of geometry list

  datatype feature = Feature of
      { geometry : geometry option
      , properties : Json.json
      , id : GeoJson.id option
      , extra : extra }

  datatype t =
      Geometry of geometry
    | Feat of feature
    | FeatureCollection of feature list * extra

  (* Accepts what `GeoJson.fromJson` accepts, except that a `bbox` member
     must be an array of numbers ("bbox must be an array of numbers").
     When it succeeds, `GeoJson.fromJson` on the same value gives
     `Ok (strip d)`. *)
  val fromJson : Json.json -> t GeoJson.resultE
  val toJson : t -> Json.json

  (* `Json.parseJson` then `fromJson`; `GeoJson.jsonToString o toJson`. *)
  val fromString : string -> t GeoJson.result
  val toString : t -> string
  val toStringIndent : int -> t -> string

  (* `GeoJson.validate (strip d)`, preceded by the issues only this tree can
     show, themselves in document order:
       - `BboxWrongLength`: RFC 7946 section 5 asks for 2*n numbers for n
         dimensions, so 4 or 6. Whether 4 or 6 suits the positions, and
         whether the numbers bound them, is not checked;
       - `NonFinite` on a bbox;
       - `MemberNotAllowed`: a member that section 7.1 keeps for other types
         (`coordinates`, `geometries` or `features` on a feature;
         `geometry`, `properties` or `features` on a geometry; the first
         four of these on a feature collection).
     Collections inside 16 others are skipped, as in `GeoJson.validate`. *)
  val validate : t -> (string * GeoJson.issue) list

  val strip : t -> GeoJson.t
  val lift : GeoJson.t -> t

  (* Structural equality as `GeoJson.eq`; bbox numbers with `Real.==`,
     foreign members in order. *)
  val eq : t * t -> bool
end

structure GeoJsonDoc :> GEO_DOC =
struct
  open Json

  type pos = real list
  type extra = {bbox : real list option, foreign : (string * Json.json) list}

  val noExtra : extra = {bbox = NONE, foreign = []}

  datatype geometry = Geom of shape * extra
  and shape =
      Point of pos
    | MultiPoint of pos list
    | LineString of pos list
    | MultiLineString of pos list list
    | Polygon of pos list list
    | MultiPolygon of pos list list list
    | Collection of geometry list

  datatype feature = Feature of
      { geometry : geometry option
      , properties : Json.json
      , id : GeoJson.id option
      , extra : extra }

  datatype t =
      Geometry of geometry
    | Feat of feature
    | FeatureCollection of feature list * extra

  structure G = GeoJson

  fun mapTR f xs = List.rev (List.foldl (fn (x, a) => f x :: a) [] xs)

  fun mapI f xs =
      let
        fun go (_, [], acc) = List.rev acc
          | go (i, x :: rest, acc) = go (i + 1, rest, f (i, x) :: acc)
      in go (0, xs, []) end

  fun allEq e ([], []) = true
    | allEq e (x :: xs, y :: ys) = e (x, y) andalso allEq e (xs, ys)
    | allEq _ _ = false

  fun lookup (kvs, key : string) =
      case List.find (fn (k, _) => k = key) kvs of
          SOME (_, v) => SOME v
        | NONE => NONE

  datatype seg = K of string | I of int

  fun segString (I i) = Int.toString i
    | segString (K k) = k

  fun pathString rsegs =
      String.concat (List.foldl (fn (s, a) => "/" :: segString s :: a) [] rsegs)

  (* (path so far, innermost first; rest of the path as text; message) *)
  exception Bad of seg list * string * string

  (* ---- reading ---- *)

  fun extraOf (path, kvs, known : string list) : extra =
      let
        fun bad () = raise Bad (K "bbox" :: path, "", "bbox must be an array of numbers")
        val bbox =
            case lookup (kvs, "bbox") of
                NONE => NONE
              | SOME (JArr xs) =>
                  SOME (mapTR (fn JInt n => Real.fromLargeInt n
                                | JReal r => r
                                | _ => bad ()) xs)
              | SOME _ => bad ()
        val foreign =
            List.rev
              (List.foldl (fn (m as (k, _), a) =>
                              if List.exists (fn n => n = k) known then a else m :: a)
                          [] kvs)
      in {bbox = bbox, foreign = foreign} end

  fun shapeOf g =
      case g of
          G.Point p => Point p
        | G.MultiPoint p => MultiPoint p
        | G.LineString p => LineString p
        | G.MultiLineString p => MultiLineString p
        | G.Polygon p => Polygon p
        | G.MultiPolygon p => MultiPolygon p
        | G.GeometryCollection gs =>
            Collection (mapTR (fn g => Geom (shapeOf g, noExtra)) gs)

  fun geometryIn (path, v) =
      case v of
          JObj kvs =>
            (case lookup (kvs, "type") of
                 SOME (JStr "GeometryCollection") =>
                   let
                     val gs =
                         case lookup (kvs, "geometries") of
                             SOME (JArr gs) =>
                               mapI (fn (i, g) =>
                                        geometryIn (I i :: K "geometries" :: path, g))
                                    gs
                           | SOME _ =>
                               raise Bad (K "geometries" :: path, "",
                                          "geometries must be an array")
                           | NONE =>
                               raise Bad (path, "",
                                          "GeometryCollection missing geometries")
                   in
                     Geom (Collection gs,
                           extraOf (path, kvs, ["type", "geometries", "bbox"]))
                   end
               | SOME (JStr s) =>
                   if s = "Feature" orelse s = "FeatureCollection"
                   then raise Bad (K "type" :: path, "", "unknown geometry type: " ^ s)
                   else
                     (* one of the six coordinate types, or an unknown one:
                        GeoJson reads the coordinates and words the error *)
                     (case G.fromJsonE v of
                          G.OkE (G.Geometry g) =>
                            Geom (shapeOf g,
                                  extraOf (path, kvs, ["type", "coordinates", "bbox"]))
                        | G.OkE _ => raise Bad (path, "", "geometry must be an object")
                        | G.ErrE {path = inner, msg} => raise Bad (path, inner, msg))
               | SOME _ => raise Bad (K "type" :: path, "", "type must be a string")
               | NONE => raise Bad (path, "", "geometry missing type"))
        | _ => raise Bad (path, "", "geometry must be an object")

  fun featureIn (path, v) =
      case v of
          JObj kvs =>
            let
              val () =
                  case lookup (kvs, "type") of
                      SOME (JStr "Feature") => ()
                    | SOME _ => raise Bad (K "type" :: path, "",
                                           "feature type must be \"Feature\"")
                    | NONE => raise Bad (path, "", "feature type must be \"Feature\"")
              val geometry =
                  case lookup (kvs, "geometry") of
                      SOME JNull => NONE
                    | SOME g => SOME (geometryIn (K "geometry" :: path, g))
                    | NONE => raise Bad (path, "", "feature missing geometry")
              val properties =
                  case lookup (kvs, "properties") of
                      SOME p => p
                    | NONE => raise Bad (path, "", "feature missing properties")
              val id =
                  case lookup (kvs, "id") of
                      SOME (JStr s) => SOME (G.IdStr s)
                    | SOME (JInt n) => SOME (G.IdInt n)
                    | SOME (JReal r) => SOME (G.IdReal r)
                    | SOME _ => raise Bad (K "id" :: path, "",
                                           "feature id must be string or number")
                    | NONE => NONE
            in
              Feature { geometry = geometry, properties = properties, id = id
                      , extra = extraOf (path, kvs,
                                         ["type", "geometry", "properties", "id", "bbox"]) }
            end
        | _ => raise Bad (path, "", "feature must be an object")

  fun topIn v =
      case v of
          JObj kvs =>
            (case lookup (kvs, "type") of
                 SOME (JStr "Feature") => Feat (featureIn ([], v))
               | SOME (JStr "FeatureCollection") =>
                   let
                     val fs =
                         case lookup (kvs, "features") of
                             SOME (JArr fs) =>
                               mapI (fn (i, f) => featureIn ([I i, K "features"], f)) fs
                           | SOME _ => raise Bad ([K "features"], "",
                                                  "features must be an array")
                           | NONE => raise Bad ([], "",
                                                "FeatureCollection missing features")
                   in
                     FeatureCollection (fs, extraOf ([], kvs, ["type", "features", "bbox"]))
                   end
               | SOME (JStr _) => Geometry (geometryIn ([], v))
               | SOME _ => raise Bad ([K "type"], "", "type must be a string")
               | NONE => raise Bad ([], "", "top-level value missing type"))
        | _ => raise Bad ([], "", "GeoJSON must be an object")

  fun fromJson v =
      G.OkE (topIn v)
      handle Bad (rsegs, inner, msg) =>
        G.ErrE {path = pathString rsegs ^ inner, msg = msg}

  fun fromString s =
      (case Json.parseJson s of
           CharParsec.Ok v =>
             (case fromJson v of
                  G.OkE d => G.Ok d
                | G.ErrE e => G.Err (G.pathErrorToString e))
         | CharParsec.Err e => G.Err (CharParsec.errorToString e))
      handle Bad (rsegs, inner, msg) =>
               G.Err (G.pathErrorToString {path = pathString rsegs ^ inner, msg = msg})
           | e => if General.exnName e = "Interrupt" then raise e   (* Poly/ML *)
                  else G.Err ("JSON parse failed: " ^ General.exnName e)

  (* ---- writing ---- *)

  fun posOut (p : pos) = JArr (mapTR JReal p)
  fun posListOut ps = JArr (mapTR posOut ps)
  fun posListListOut pss = JArr (mapTR posListOut pss)

  (* `type`, `bbox`, the type's own members, then the foreign members *)
  fun objectOut (typeName, {bbox, foreign} : extra, members) =
      JObj (("type", JStr typeName)
            :: (case bbox of
                    SOME b => [("bbox", JArr (mapTR JReal b))]
                  | NONE => [])
            @ members @ foreign)

  fun geometryOut (Geom (shape, extra)) =
      let
        fun coords (name, v) = objectOut (name, extra, [("coordinates", v)])
      in
        case shape of
            Point p => coords ("Point", posOut p)
          | MultiPoint ps => coords ("MultiPoint", posListOut ps)
          | LineString ps => coords ("LineString", posListOut ps)
          | MultiLineString pss => coords ("MultiLineString", posListListOut pss)
          | Polygon pss => coords ("Polygon", posListListOut pss)
          | MultiPolygon psss =>
              coords ("MultiPolygon", JArr (mapTR posListListOut psss))
          | Collection gs =>
              objectOut ("GeometryCollection", extra,
                         [("geometries", JArr (mapTR geometryOut gs))])
      end

  fun idOut (G.IdStr s) = JStr s
    | idOut (G.IdInt n) = JInt n
    | idOut (G.IdReal r) = JReal r

  fun featureOut (Feature {geometry, properties, id, extra}) =
      objectOut ("Feature", extra,
                 ("geometry", case geometry of
                                  NONE => JNull
                                | SOME g => geometryOut g)
                 :: ("properties", properties)
                 :: (case id of SOME i => [("id", idOut i)] | NONE => []))

  fun toJson t =
      case t of
          Geometry g => geometryOut g
        | Feat f => featureOut f
        | FeatureCollection (fs, extra) =>
            objectOut ("FeatureCollection", extra,
                       [("features", JArr (mapTR featureOut fs))])

  fun toString t = G.jsonToString (toJson t)
  fun toStringIndent n t = G.jsonToStringIndent n (toJson t)

  (* ---- to and from GeoJson ---- *)

  fun stripGeometry (Geom (shape, _)) =
      case shape of
          Point p => G.Point p
        | MultiPoint p => G.MultiPoint p
        | LineString p => G.LineString p
        | MultiLineString p => G.MultiLineString p
        | Polygon p => G.Polygon p
        | MultiPolygon p => G.MultiPolygon p
        | Collection gs => G.GeometryCollection (mapTR stripGeometry gs)

  fun stripFeature (Feature {geometry, properties, id, ...}) =
      G.Feature { geometry = Option.map stripGeometry geometry
                , properties = properties
                , id = Option.map G.idToString id }

  fun strip t =
      case t of
          Geometry g => G.Geometry (stripGeometry g)
        | Feat f => G.Feat (stripFeature f)
        | FeatureCollection (fs, _) => G.FeatureCollection (mapTR stripFeature fs)

  fun liftGeometry g = Geom (shapeOf g, noExtra)

  fun liftFeature (G.Feature {geometry, properties, id}) =
      Feature { geometry = Option.map liftGeometry geometry
              , properties = properties
              , id = Option.map G.IdStr id
              , extra = noExtra }

  fun lift t =
      case t of
          G.Geometry g => Geometry (liftGeometry g)
        | G.Feat f => Feat (liftFeature f)
        | G.FeatureCollection fs => FeatureCollection (mapTR liftFeature fs, noExtra)

  (* ---- validation ---- *)

  fun foldI f z xs =
      #2 (List.foldl (fn (x, (i, a)) => (i + 1, f (i, x, a))) (0, z) xs)

  fun checkExtra (path, {bbox, foreign} : extra, reserved : string list, acc) =
      let
        val at = K "bbox" :: path
        val acc =
            case bbox of
                NONE => acc
              | SOME b =>
                  let
                    val n = List.length b
                    val acc = if n = 4 orelse n = 6 then acc
                              else (at, G.BboxWrongLength n) :: acc
                  in
                    case List.find (fn (_, x) => not (Real.isFinite x))
                                   (mapI (fn ix => ix) b) of
                        SOME (i, _) => (at, G.NonFinite i) :: acc
                      | NONE => acc
                  end
      in
        List.foldl (fn ((k, _), a) =>
                       if List.exists (fn r => r = k) reserved
                       then (K k :: path, G.MemberNotAllowed k) :: a else a)
                   acc foreign
      end

  (* the depth limit is that of GeoJson.validate *)
  fun checkGeometry (path, depth, Geom (shape, extra), acc) =
      let
        fun own () = checkExtra (path, extra, ["geometry", "properties", "features"], acc)
      in
        case shape of
            Collection gs =>
              if depth >= 16 then acc
              else foldI (fn (i, g, a) =>
                             checkGeometry (I i :: K "geometries" :: path, depth + 1, g, a))
                         (own ()) gs
          | _ => own ()
      end

  fun checkFeature (path, Feature {geometry, extra, ...}, acc) =
      let
        val acc = checkExtra (path, extra, ["coordinates", "geometries", "features"], acc)
      in
        case geometry of
            SOME g => checkGeometry (K "geometry" :: path, 0, g, acc)
          | NONE => acc
      end

  fun validate t =
      let
        val found =
            case t of
                Geometry g => checkGeometry ([], 0, g, [])
              | Feat f => checkFeature ([], f, [])
              | FeatureCollection (fs, extra) =>
                  foldI (fn (i, f, a) => checkFeature ([I i, K "features"], f, a))
                        (checkExtra ([], extra,
                                     ["coordinates", "geometries", "geometry", "properties"],
                                     []))
                        fs
      in
        List.foldl (fn ((rsegs, i), a) => (pathString rsegs, i) :: a)
                   (G.validate (strip t)) found
      end

  (* ---- equality ---- *)

  fun eqPos (p : pos, q : pos) = allEq Real.== (p, q)

  fun eqExtra (a : extra, b : extra) =
      (case (#bbox a, #bbox b) of
           (NONE, NONE) => true
         | (SOME x, SOME y) => eqPos (x, y)
         | _ => false)
      andalso allEq (fn ((k, v), (l, w)) => k = l andalso G.eqJson (v, w))
                    (#foreign a, #foreign b)

  fun eqGeometry (Geom (s, x), Geom (t, y)) =
      eqExtra (x, y)
      andalso
      (case (s, t) of
           (Point p, Point q) => eqPos (p, q)
         | (MultiPoint p, MultiPoint q) => allEq eqPos (p, q)
         | (LineString p, LineString q) => allEq eqPos (p, q)
         | (MultiLineString p, MultiLineString q) => allEq (allEq eqPos) (p, q)
         | (Polygon p, Polygon q) => allEq (allEq eqPos) (p, q)
         | (MultiPolygon p, MultiPolygon q) => allEq (allEq (allEq eqPos)) (p, q)
         | (Collection p, Collection q) => allEq eqGeometry (p, q)
         | _ => false)

  fun eqId (a, b) =
      case (a, b) of
          (NONE, NONE) => true
        | (SOME (G.IdStr x), SOME (G.IdStr y)) => x = y
        | (SOME (G.IdInt x), SOME (G.IdInt y)) => x = y
        | (SOME (G.IdReal x), SOME (G.IdReal y)) => Real.== (x, y)
        | _ => false

  fun eqFeature (Feature a, Feature b) =
      eqId (#id a, #id b)
      andalso eqExtra (#extra a, #extra b)
      andalso (case (#geometry a, #geometry b) of
                   (NONE, NONE) => true
                 | (SOME g, SOME h) => eqGeometry (g, h)
                 | _ => false)
      andalso G.eqJson (#properties a, #properties b)

  fun eq (a, b) =
      case (a, b) of
          (Geometry g, Geometry h) => eqGeometry (g, h)
        | (Feat f, Feat g) => eqFeature (f, g)
        | (FeatureCollection (fs, x), FeatureCollection (gs, y)) =>
            eqExtra (x, y) andalso allEq eqFeature (fs, gs)
        | _ => false
end

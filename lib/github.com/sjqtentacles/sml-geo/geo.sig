(* geo.sig

   GeoJSON (RFC 7946) typed geometry model with parser, serializer, and
   bounding-box computation.

   The GeoJSON specification (RFC 7946) defines a JSON encoding for geographic
   data. This module provides a typed SML abstract syntax tree mirroring the
   spec's geometry and feature hierarchy, plus conversions to and from the
   `Json.json` value tree supplied by the vendored sml-json library.

   Positions
   ---------
   A `pos` is a list of reals: `[longitude, latitude]` or `[longitude,
   latitude, altitude]`. RFC 7946 section 3.1.1 requires at least two
   elements; the optional altitude is the third. This module does not enforce
   a minimum length at the type level -- a position with fewer than two
   coordinates is a data error, not a type error -- but the parser validates
   on the way in.

   Geometry
   --------
   The seven geometry types of RFC 7946 section 3.1:

     - `Point of pos` -- a single position.
     - `MultiPoint of pos list` -- several positions.
     - `LineString of pos list` -- two or more positions forming a line.
     - `MultiLineString of pos list list` -- several lines.
     - `Polygon of pos list list` -- a linear ring (the exterior boundary)
       plus zero or more interior rings (holes). RFC 7946 section 3.1.6
       requires the first ring to be the exterior; subsequent rings are holes.
     - `MultiPolygon of pos list list list` -- several polygons.
     - `GeometryCollection of geometry list` -- a heterogeneous collection.

   Features and FeatureCollections
   -------------------------------
   A `feature` is `{geometry, properties, id}`: an optional geometry, a JSON
   value for properties (an object, or `JNull` per section 3.2), and an
   optional identifier (string or number, represented here as `string option`
   after stringification; a negative number keeps its JSON `-` sign). A `FeatureCollection` is a list of features.

   The top-level `t` is the union of a bare geometry, a feature, or a
   feature collection, matching the three valid GeoJSON top-level types.

   Parsing
   -------
   `GeoJsonParser.fromJson` takes a `Json.json` value and validates its
   structure, returning `Ok t` or `Err msg`. The parser checks `type`
   discriminants, coordinate array shapes, and required members. It does
   not validate ring closure (section 3.1.6 requires the first and last
   positions of a ring to be identical) -- that is a data-quality check
   left to the caller.

   Serialization
   -------------
   `GeoJsonSerializer.toJson` produces a `Json.json` value in the canonical
   member order of RFC 7946: `type` first, then `coordinates` (or
   `geometries` for a collection), then `properties`/`geometry`/`features`
   for features and collections, and a feature's `id` last.

   Bounding box
   ------------
   `GeoJsonBbox.bbox` computes the bounding box of a geometry as
   `(minLon, minLat, maxLon, maxLat)`, the four-number form of RFC 7946
   section 5. (The six-number 3D form is `bbox3`; `bbox` ignores
   altitude.)

   `GeoJsonParser`, `GeoJsonSerializer` and `GeoJsonBbox` are other names for
   the one structure `GeoJson`. *)

signature GEO =
sig
  type pos = real list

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

  (* ---- Parser ---- *)

  datatype 'a result = Ok of 'a | Err of string

  (* Parse a `Json.json` value as a GeoJSON geometry, feature, or feature
     collection. Validates `type` discriminants and coordinate array shapes.
     Returns `Err msg` on any structural violation. *)
  val fromJson : Json.json -> t result

  (* ---- Serializer ---- *)

  (* Serialize a GeoJSON value to a `Json.json` tree in canonical member
     order: `type` first, then `coordinates`/`geometries`, then the
     feature/collection members. *)
  val toJson : t -> Json.json

  (* ---- Bounding box ---- *)

  (* Compute the bounding box of a geometry as
     `(minLon, minLat, maxLon, maxLat)`. For a `GeometryCollection`, the
     box is the union of the members' boxes. Raises `Fail` when there is no
     box: the geometry has no positions (the parser accepts
     `{"type":"MultiPoint","coordinates":[]}`), or a position has fewer than
     two coordinates. *)
  val bbox : geometry -> real * real * real * real

  (* Total form of `bbox`: `NONE` where `bbox` raises. *)
  val bboxOpt : geometry -> (real * real * real * real) option

  (* ====================================================================
     Additions. Everything above is unchanged; the functions below are
     new names and do not alter `fromJson`, `toJson`, `bbox` or `bboxOpt`.
     None of them raises unless its comment says so.
     ==================================================================== *)

  (* ---- Traversal ---- *)

  (* The RFC 7946 `type` string: "Point", "MultiPoint", "LineString",
     "MultiLineString", "Polygon", "MultiPolygon" or "GeometryCollection". *)
  val geometryType : geometry -> string

  (* Fold over every position in document order (the order `toJson` writes
     them; members of a GeometryCollection left to right, nested collections
     included). Linear, constant stack apart from collection nesting. *)
  val foldPositions : (pos * 'a -> 'a) -> 'a -> geometry -> 'a

  (* All positions in document order. *)
  val positions : geometry -> pos list

  (* Apply a function to every position, keeping the shape. *)
  val mapPositions : (pos -> pos) -> geometry -> geometry

  (* Apply a function to every top-level geometry of a value: the bare
     geometry, a feature's geometry, or each feature's geometry in a
     collection. Null geometries stay null. *)
  val mapGeometry : (geometry -> geometry) -> t -> t

  (* ---- Equality ---- *)

  (* `geometry` holds reals, so it has no `=`. These compare shape and
     numbers with `Real.==`: 0.0 equals ~0.0, and a NaN equals nothing, not
     even itself. *)
  val eqGeometry : geometry * geometry -> bool

  (* JSON values compared structurally: same constructors, object members in
     the same order, `JReal`s with `Real.==`. `JInt 1` differs from
     `JReal 1.0`. *)
  val eqJson : Json.json * Json.json -> bool

  val eqFeature : feature * feature -> bool
  val eq : t * t -> bool

  (* ---- Bounding boxes ---- *)

  (* `bboxOpt` for any GeoJSON value: the union over a feature's geometry or
     over every feature of a collection. Null geometries and geometries
     without positions contribute nothing; `NONE` when nothing contributes or
     when some position has fewer than two numbers. On a bare geometry it
     returns exactly what `bboxOpt` returns. Like `bbox`, it merges with
     `Real.min` and `Real.max`, which skip a NaN and which MLton and Poly/ML
     resolve differently when 0.0 meets ~0.0: the sign of a zero corner can
     differ between the two compilers. *)
  val bboxOf : t -> (real * real * real * real) option

  (* The six-number form of RFC 7946 section 5:
     `[minLon, minLat, minAlt, maxLon, maxLat, maxAlt]`. `NONE` when there is
     no position or some position has fewer than three numbers. *)
  val bbox3 : geometry -> real list option

  (* The narrowest box containing every position when longitude is treated
     as a circle (RFC 7946 section 5.2): `(west, south, east, north)`, where
     `west > east` means the box crosses the antimeridian. The box is the
     complement of the widest empty gap between the longitudes present; when
     no interior gap is wider than the gap across the antimeridian the
     result is the ordinary `(minLon, minLat, maxLon, maxLat)`.

     Only the vertices are looked at. An edge more than 180 degrees of
     longitude long is not seen to go the long way round (RFC 7946 section
     3.1.1 makes it a straight line in lon/lat), so the box of a line or
     polygon with such edges can leave the shape out: the line from
     [-100,0] to [100,0] gives west 100, east -100, and a rectangle round
     the whole world gives west 180, east -180, a box of no width. Use
     `bbox` for those. `NONE` when there is
     no position, a position has fewer than two numbers, or a longitude is
     NaN or outside -180..180. O(n log n). *)
  val bboxWrapped : geometry -> (real * real * real * real) option

  (* A box as the JSON array of a `bbox` member: four `JReal`s in the order
     given. *)
  val bboxToJson : real * real * real * real -> Json.json

  (* ---- Errors with a location ---- *)

  (* `path` is an RFC 6901 JSON Pointer to the offending value, such as
     "/features/3/geometry/coordinates/0/1"; "" is the whole document. *)
  type pathError = {path : string, msg : string}

  datatype 'a resultE = OkE of 'a | ErrE of pathError

  (* "path: msg", or just the message when the path is "". *)
  val pathErrorToString : pathError -> string

  (* `fromJson` with a located error. It succeeds exactly when `fromJson`
     does and then returns the same value. The message is `fromJson`'s,
     except that a member of the wrong JSON type is named as such instead of
     being reported missing: "geometries must be an array", "features must
     be an array", and "type must be a string" (for a geometry or the
     top-level value). Lists are walked iteratively. *)
  val fromJsonE : Json.json -> t resultE

  (* ---- Strings ---- *)

  (* Parse GeoJSON text: `Json.parseJson` followed by `fromJsonE`. A syntax
     error gives the JSON parser's message; a structural error gives
     `pathErrorToString`. *)
  val fromString : string -> t result
  val fromStringE : string -> t resultE

  (* A real as a JSON number: the shortest decimal that reads back as the
     same double (Burger and Dybvig's free-format algorithm, in exact integer
     arithmetic, so the text is the same under every compiler). When two
     shortest decimals are equally near, the one larger in magnitude is
     written. Always has a
     fraction or an exponent ("102.0", "0.5", "1e21", "1.5e-9"), so it reads
     back as a `JReal`; ~0.0 is "-0.0". NaN and the infinities, which JSON
     cannot express, are written "null". *)
  val realToString : real -> string

  (* A real with at most `n` decimal places (a negative `n` counts as 0),
     rounded half-to-even on the exact binary value, trailing zeros removed
     down to one: `realToFixed 3 1.23456` is "1.235", `realToFixed 3 2.0` is
     "2.0", `realToFixed 0 2.5` is "2". A value that rounds to zero loses its
     sign. NaN and the infinities are "null". *)
  val realToFixed : int -> real -> string

  (* Compact JSON text for any `Json.json` value, reals as `realToString`.
     Strings are escaped as RFC 8259 requires (quote, backslash and bytes
     below 0x20); other bytes pass through. *)
  val jsonToString : Json.json -> string

  (* The same, one member or element per line, indented by `n` spaces per
     level (a negative `n` counts as 0). An array holding only numbers, such
     as a position, stays on one line. *)
  val jsonToStringIndent : int -> Json.json -> string

  (* `jsonToString o toJson` and `jsonToStringIndent n o toJson`. Text
     written by `toString` and read back by `fromString` gives an `eq` value
     whenever every coordinate is finite. *)
  val toString : t -> string
  val toStringIndent : int -> t -> string

  (* Compact text with coordinates written by `realToFixed n` (RFC 7946
     section 11.2 suggests six places). Properties and ids are written in
     full. *)
  val toStringPrec : int -> t -> string

  (* ---- Feature ids ---- *)

  (* A feature id as RFC 7946 section 3.2 has it: a string or a number.
     `feature` keeps ids as text (see above); `GeoJsonDoc` keeps this type.
     `idToString` is the text `fromJson` stores for each form. *)
  datatype id = IdStr of string | IdInt of IntInf.int | IdReal of real
  val idToString : id -> string

  (* ---- Validation ---- *)

  datatype issue =
      PositionTooShort of int     (* fewer than 2 numbers; how many *)
    | PositionTooLong of int      (* more than 3 numbers; how many *)
    | NonFinite of int            (* index of the first NaN or infinity *)
    | LonOutOfRange of real       (* outside -180..180 *)
    | LatOutOfRange of real       (* outside -90..90 *)
    | LineTooShort of int         (* LineString with fewer than 2 positions *)
    | RingTooShort of int         (* linear ring with fewer than 4 positions *)
    | RingNotClosed               (* first and last positions differ *)
    | ExteriorClockwise           (* first ring of a polygon runs clockwise *)
    | HoleCounterClockwise        (* a later ring runs counter-clockwise *)
    | NestedCollection            (* GeometryCollection inside another *)
    | CollectionTooDeep           (* GeometryCollection inside 16 others; its
                                     contents were not checked *)
    | PropertiesNotObject         (* properties is neither object nor null *)
    | BboxWrongLength of int      (* not 4 or 6 numbers; how many *)
    | MemberNotAllowed of string  (* a member reserved for other types *)
  (* The last two come from `GeoJsonDoc.validate` only: this type keeps
     neither bbox nor foreign members. *)

  val issueToString : issue -> string

  (* Checks that `fromJson` leaves to the caller, from RFC 7946 sections
     3.1.1 (positions), 3.1.4 (LineString), 3.1.6 (rings, right-hand rule),
     3.1.8 (nested collections), 3.2 (properties) and 4 (coordinate range).
     Each issue comes with the JSON Pointer of the value it is about, in
     the document `toJson` writes; the list is in document order, a
     container's own issues before those of its positions. `[]` means no
     issue was found. Winding is judged by the exact sign of the area and
     only for a ring that is closed, has four or more positions and only
     finite coordinates.

     A GeometryCollection inside 16 others is reported as
     `CollectionTooDeep` in place of `NestedCollection` and not looked into.
     That bounds the length of the paths, so the output stays proportional
     to the document. *)
  val validate : t -> (string * issue) list
  val validateGeometry : geometry -> (string * issue) list

  (* Planar signed area of a ring by the shoelace formula on (lon, lat),
     in square degrees: positive when the ring runs counter-clockwise. The
     closing edge is implied; positions with fewer than two numbers are
     skipped. The sum is exact and is rounded once, to the nearest double,
     so the result is the same under every compiler and its sign is right
     however small or thin the ring. (An area below about 2.5e-324 rounds to
     zero, one too large for a double to an infinity.) NaN when a longitude
     or latitude is not finite. It does not know about the antimeridian: for
     a ring written across it without cutting, such as longitudes 170, -170,
     -170, 170, it measures the shape that goes round the other way. *)
  val signedArea : pos list -> real

  (* Apply the right-hand rule of RFC 7946 section 3.1.6: reverse every
     polygon ring that runs the wrong way, so exterior rings run
     counter-clockwise and holes clockwise. The direction is the exact sign
     of the area of the doubles given. Rings of zero area or with a longitude
     or latitude that is not finite, and all other geometries, are returned
     as they are; members of a GeometryCollection are rewound too. Like
     `validate` and `signedArea` it does not know about the antimeridian: a
     ring written across it must be cut first (section 3.1.9), or its
     direction is misjudged. *)
  val rewind : geometry -> geometry
end

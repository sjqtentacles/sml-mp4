structure Mp4 :> MP4 =
struct
  datatype box = Box of
    { kind : string
    , size : int
    , offset : int
    , dataOffset : int
    , children : box list }

  fun kind       (Box b) = #kind b
  fun size       (Box b) = #size b
  fun offset     (Box b) = #offset b
  fun dataOffset (Box b) = #dataOffset b
  fun children   (Box b) = #children b
  fun payloadLength (Box b) = #size b - (#dataOffset b - #offset b)

  fun byte (v,i) = Word8.toInt (Word8Vector.sub (v,i))

  (* 32- and 64-bit fields do not fit a 32-bit `int`, so they are read as
     LargeInt.int. *)
  fun uint (v, i, n) : LargeInt.int =
    let fun go (j, acc) =
          if j >= n then acc
          else go (j + 1, acc * 256 + Word8.toLargeInt (Word8Vector.sub (v, i + j)))
    in go (0, 0) end

  fun u32 (v,i) = uint (v, i, 4)
  fun u64 (v,i) = uint (v, i, 8)

  (* NONE if the value does not fit `int`. *)
  fun toInt (n : LargeInt.int) = SOME (LargeInt.toInt n) handle Overflow => NONE

  fun kindAt (v,i) = String.implode (List.tabulate (4, fn j => Char.chr (byte (v,i+j))))

  val containers =
    ["moov","trak","mdia","minf","stbl","udta","dinf","edts","mvex","moof","traf"]

  fun isContainer k = List.exists (fn c => c = k) containers

  (* Header length and declared size of the box at `off`; needs off + 8 <= limit. *)
  fun header (v, off, limit) =
    let val sz32 = u32 (v, off)
    in
      if sz32 = 1 andalso limit - off >= 16 then (16, u64 (v, off + 8))
      else (8, sz32)
    end

  fun parseBox (v, off, limit) =
    if limit - off < 8 then NONE
    else
      let
        val k = kindAt (v, off + 4)
        val (headerLen, sz) = header (v, off, limit)
        val avail = limit - off
        (* effective size: at least the header, at most what encloses the box *)
        val size = if sz = 0 orelse sz > LargeInt.fromInt avail then avail
                   else Int.max (headerLen, LargeInt.toInt sz)
        val endOff = off + size
        val dataOff = off + headerLen
        val children =
          if isContainer k andalso dataOff < endOff
          then parseRange (v, dataOff, endOff)
          else []
      in
        SOME (Box { kind = k, size = size, offset = off
                  , dataOffset = dataOff, children = children }, endOff)
      end

  and parseRange (v, start, limit) =
    let fun loop (off, acc) =
          if limit - off < 8 then List.rev acc
          else case parseBox (v, off, limit) of
                   NONE => List.rev acc
                 | SOME (b, n) => if n <= off then List.rev acc
                                  else loop (n, b :: acc)
    in loop (start, []) end

  fun parse v = parseRange (v, 0, Word8Vector.length v)

  fun declaredSize v (Box b) = #2 (header (v, #offset b, #dataOffset b))

  fun findAll target boxes =
    List.concat
      (List.map (fn (b as Box { kind, children, ... }) =>
                    (if kind = target then [b] else []) @ findAll target children)
                boxes)

  fun find target boxes =
    case findAll target boxes of [] => NONE | b :: _ => SOME b

  (* Direct children at every step, trying each matching sibling in turn. *)
  fun path [] _ = NONE
    | path _ [] = NONE
    | path (k :: ks) ((b as Box { kind, children, ... }) :: rest) =
        if kind <> k then path (k :: ks) rest
        else if List.null ks then SOME b
        else (case path ks children of
                  NONE => path (k :: ks) rest
                | found => found)

  fun payload v (Box b) =
    let
      val start = #dataOffset b
      val len0 = #size b - (#dataOffset b - #offset b)
      val avail = Word8Vector.length v - start
      val len = Int.max (0, Int.min (len0, avail))
    in
      Word8VectorSlice.vector (Word8VectorSlice.slice (v, start, SOME len))
    end

  (* ---- typed box parsing; offsets are relative to the file vector ---- *)

  (* Number of payload bytes of a box that are present in the vector. *)
  fun present v (Box b) =
    Int.min (#size b - (#dataOffset b - #offset b),
             Word8Vector.length v - #dataOffset b)

  fun ftypLarge v (box as Box b) =
    let
      val d = #dataOffset b
      val len = present v box
    in
      if #kind b <> "ftyp" orelse len < 8 then NONE
      else
        SOME { major = kindAt (v, d)
             , minor = u32 (v, d + 4)
             , compatible = List.tabulate ((len - 8) div 4,
                                           fn i => kindAt (v, d + 8 + i*4)) }
    end

  fun ftyp v box =
    case ftypLarge v box of
        NONE => NONE
      | SOME { major, minor, compatible } =>
          Option.map (fn n => { major = major, minor = n, compatible = compatible })
                     (toInt minor)

  fun fullBox v (box as Box b) =
    let val d = #dataOffset b
    in
      if present v box < 4 then raise Subscript
      else { version = byte (v, d), flags = byte (v, d+1)*65536 + byte (v, d+2)*256 + byte (v, d+3) }
    end

  (* The two fields the header boxes are read for: a 32-bit one and the
     duration, given their offsets in the payload for version 0 and 1. NONE if
     the kind differs or the payload is too short to hold them. *)
  fun headerFields (wanted, (a0, d0), (a1, d1)) v (box as Box b) =
    let
      val d = #dataOffset b
      val len = present v box
    in
      if #kind b <> wanted orelse len < 4 then NONE
      else if byte (v, d) = 1 then
        if len < d1 + 8 then NONE else SOME (u32 (v, d + a1), u64 (v, d + d1))
      else
        if len < d0 + 4 then NONE else SOME (u32 (v, d + a0), u32 (v, d + d0))
    end

  (* mvhd and mdhd payload after the 4-byte FullBox header:
     v0: creation(4) modification(4) timescale(4) duration(4)
     v1: creation(8) modification(8) timescale(4) duration(8)
     tkhd:
     v0: creation(4) modification(4) trackId(4) reserved(4) duration(4)
     v1: creation(8) modification(8) trackId(4) reserved(4) duration(8) *)
  val mvhdFields = headerFields ("mvhd", (12, 16), (20, 24))
  val mdhdFields = headerFields ("mdhd", (12, 16), (20, 24))
  val tkhdFields = headerFields ("tkhd", (12, 20), (20, 28))

  fun timed (t, d) = { timescale = t, duration = d }
  fun track (t, d) = { trackId = t, duration = d }

  fun mvhdLarge v box = Option.map timed (mvhdFields v box)
  fun mdhdLarge v box = Option.map timed (mdhdFields v box)
  fun tkhdLarge v box = Option.map track (tkhdFields v box)

  (* Both fields as `int`, or NONE if either does not fit. *)
  fun narrow NONE = NONE
    | narrow (SOME (a, d)) =
        (case (toInt a, toInt d) of
             (SOME a, SOME d) => SOME (a, d)
           | _ => NONE)

  fun mvhd v box = Option.map timed (narrow (mvhdFields v box))
  fun mdhd v box = Option.map timed (narrow (mdhdFields v box))
  fun tkhd v box = Option.map track (narrow (tkhdFields v box))

  fun movieDuration v boxes =
    case path ["moov","mvhd"] boxes of
        NONE => NONE
      | SOME (box as Box b) =>
          (case mvhdFields v box of
               NONE => NONE
             | SOME (timescale, duration) =>
                 let
                   (* all ones in the field's own width: duration unknown *)
                   val unknown : LargeInt.int =
                     if byte (v, #dataOffset b) = 1 then 18446744073709551615
                     else 4294967295
                 in
                   if timescale = 0 orelse duration = unknown then NONE
                   else SOME (Real.fromLargeInt duration
                              / Real.fromLargeInt timescale)
                 end)

  fun toString boxes =
    let
      fun indent 0 = "" | indent n = "  " ^ indent (n-1)
      fun go depth (Box b) =
        indent depth ^ #kind b ^ " (size=" ^ Int.toString (#size b)
        ^ ", off=" ^ Int.toString (#offset b) ^ ")\n"
        ^ String.concat (List.map (go (depth+1)) (#children b))
    in
      String.concat (List.map (go 0) boxes)
    end
end

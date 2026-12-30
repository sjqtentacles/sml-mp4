signature MP4 =
sig
  (* An ISO BMFF box.
       kind       : the 4-character box type
       size       : the box size in bytes (header + payload) as it lies in the
                    file: a size-0 box runs to the end of what encloses it, and
                    a declared size that is too small for the header or runs
                    past the enclosing box or file is clamped to fit. See
                    `declaredSize` for the size field as written.
       offset     : byte offset of the box header within the file
       dataOffset : byte offset of the box payload (after size+type, and after
                    the 64-bit largesize when present)
       children   : parsed sub-boxes for container boxes ([] for leaves) *)
  datatype box = Box of
    { kind : string
    , size : int
    , offset : int
    , dataOffset : int
    , children : box list }

  (* field accessors *)
  val kind       : box -> string
  val size       : box -> int
  val offset     : box -> int
  val dataOffset : box -> int
  val children   : box -> box list
  (* byte length of the payload (size - header). *)
  val payloadLength : box -> int

  (* Recursive parse: known container boxes are descended into. *)
  val parse : Word8Vector.vector -> box list

  (* The size field as written in the box header (the largesize when present),
     read from the vector the box was parsed from. Larger than `size` when the
     box is cut short, and 0 for a box that runs to the end of the file. *)
  val declaredSize : Word8Vector.vector -> box -> LargeInt.int

  val isContainer : string -> bool

  (* Recursively collect all boxes of a given kind (depth-first, pre-order). *)
  val findAll : string -> box list -> box list
  (* The first box of a given kind, if any. *)
  val find    : string -> box list -> box option
  (* Follow a path of kinds (e.g. ["moov","trak","mdia"]), returning the box at
     the end of the first matching chain. The first kind is looked up in the given
     boxes and each later one among the direct children of the previous match;
     every matching sibling is tried. Use `find` to search at any depth. *)
  val path    : string list -> box list -> box option

  (* The raw payload bytes of a box, sliced from the original vector. *)
  val payload : Word8Vector.vector -> box -> Word8Vector.vector

  (* ---- typed box parsing ----

     Each parser but `fullBox` returns NONE for a box of another kind or one
     whose payload is too short. The `int` versions also return NONE when a
     field does not fit `int` (at 2^31 and above on MLton); the `...Large`
     versions never do. Durations are raw: all ones (2^32-1 in version 0,
     2^64-1 in version 1) means that the duration is unknown. *)

  (* ftyp: (majorBrand, minorVersion, compatibleBrands). *)
  val ftyp : Word8Vector.vector -> box -> { major : string, minor : int, compatible : string list } option
  val ftypLarge : Word8Vector.vector -> box -> { major : string, minor : LargeInt.int, compatible : string list } option

  (* FullBox header: (version, flags) read from the first 4 payload bytes.
     Raises Subscript if the payload is shorter than that. *)
  val fullBox : Word8Vector.vector -> box -> { version : int, flags : int }

  (* mvhd: movie header timescale + duration (handles version 0 and 1). *)
  val mvhd : Word8Vector.vector -> box -> { timescale : int, duration : int } option
  val mvhdLarge : Word8Vector.vector -> box -> { timescale : LargeInt.int, duration : LargeInt.int } option
  (* tkhd: track header timescale is implicit; returns trackId + duration. *)
  val tkhd : Word8Vector.vector -> box -> { trackId : int, duration : int } option
  val tkhdLarge : Word8Vector.vector -> box -> { trackId : LargeInt.int, duration : LargeInt.int } option
  (* mdhd: media header timescale + duration. *)
  val mdhd : Word8Vector.vector -> box -> { timescale : int, duration : int } option
  val mdhdLarge : Word8Vector.vector -> box -> { timescale : LargeInt.int, duration : LargeInt.int } option

  (* Movie duration in seconds from the moov/mvhd (duration / timescale). NONE if
     there is no usable mvhd, its timescale is 0 or its duration is unknown. *)
  val movieDuration : Word8Vector.vector -> box list -> real option

  (* A short human-readable dump of the box tree. *)
  val toString : box list -> string
end

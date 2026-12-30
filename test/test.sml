structure Tests = struct open Harness structure M = Mp4
fun u32 n = String.implode (List.map Char.chr [(n div 16777216) mod 256, (n div 65536) mod 256, (n div 256) mod 256, n mod 256])
fun u64hi0 lo = u32 0 ^ u32 lo
fun bytes s = Word8Vector.fromList (List.map (Word8.fromInt o Char.ord) (String.explode s))
fun kindOf b = M.kind b
fun sizeOf b = M.size b
fun kidsOf b = M.children b

fun run () = let
  (* ---- structural parsing (kept) ---- *)
  val () = section "single ftyp box"
  val ftyp = bytes (u32 8 ^ "ftyp")
  val boxes = M.parse ftyp
  val () = checkInt "one box" (1, List.length boxes)
  val () = checkString "kind is ftyp" ("ftyp", kindOf (hd boxes))
  val () = checkInt "size is 8" (8, sizeOf (hd boxes))
  val () = checkInt "offset 0" (0, M.offset (hd boxes))
  val () = checkInt "dataOffset 8" (8, M.dataOffset (hd boxes))

  val () = section "multiple top-level boxes"
  val data = bytes (u32 16 ^ "ftyp" ^ "isom\000\000\002\000" ^ u32 8 ^ "free")
  val bs = M.parse data
  val () = checkInt "two boxes" (2, List.length bs)
  val () = checkString "second kind free" ("free", kindOf (List.nth (bs, 1)))
  val () = checkInt "free offset 16" (16, M.offset (List.nth (bs, 1)))

  val () = section "truncated / empty input"
  val () = checkInt "empty -> no boxes" (0, List.length (M.parse (bytes "")))
  val () = checkInt "less than 8 bytes -> no boxes" (0, List.length (M.parse (bytes "abc")))

  val () = section "isContainer"
  val () = checkBool "moov is container" (true, M.isContainer "moov")
  val () = checkBool "ftyp is not container" (false, M.isContainer "ftyp")

  val () = section "recursive + nested + largesize"
  val moov = bytes (u32 16 ^ "moov" ^ u32 8 ^ "mvhd")
  val mb = M.parse moov
  val () = checkInt "moov has one child" (1, List.length (kidsOf (hd mb)))
  val () = checkString "child is mvhd" ("mvhd", kindOf (hd (kidsOf (hd mb))))
  val mdia = u32 8 ^ "mdia"
  val trak = u32 (8 + 8) ^ "trak" ^ mdia
  val moov2 = u32 (8 + String.size trak) ^ "moov" ^ trak
  val nb = M.parse (bytes moov2)
  val () = checkString "nested mdia"
             ("mdia", kindOf (hd (kidsOf (hd (kidsOf (hd nb))))))
  val big = bytes (u32 1 ^ "free" ^ u64hi0 16)
  val () = checkInt "64-bit size 16" (16, sizeOf (hd (M.parse big)))

  (* ---- find / path ---- *)
  val () = section "find / path"
  val tree = M.parse (bytes moov2)
  val () = checkInt "findAll trak" (1, List.length (M.findAll "trak" tree))
  val () = checkBool "find moov" (true, Option.isSome (M.find "moov" tree))
  val () = checkBool "find absent" (false, Option.isSome (M.find "stco" tree))
  val () = checkBool "path moov/trak/mdia"
             (true, case M.path ["moov","trak","mdia"] tree of
                        SOME b => M.kind b = "mdia" | NONE => false)
  val () = checkBool "path miss" (false, Option.isSome (M.path ["moov","stbl"] tree))

  (* ---- ftyp brands ---- *)
  val () = section "ftyp brands"
  val ftypData =
    bytes (u32 (8 + 4 + 4 + 8) ^ "ftyp" ^ "isom" ^ u32 512 ^ "isom" ^ "avc1")
  val ft = M.ftyp ftypData (hd (M.parse ftypData))
  val () = checkBool "ftyp parsed" (true, Option.isSome ft)
  val ftv = valOf ft
  val () = checkString "major brand" ("isom", #major ftv)
  val () = checkInt "minor version" (512, #minor ftv)
  val () = checkStringList "compatible brands" (["isom","avc1"], #compatible ftv)

  (* ---- FullBox version/flags ---- *)
  val () = section "FullBox version/flags"
  (* a generic full box: version=1, flags=0x000007 *)
  val fbData = bytes (u32 12 ^ "hdlr" ^ "\001\000\000\007")
  val fb = M.fullBox fbData (hd (M.parse fbData))
  val () = checkInt "version 1" (1, #version fb)
  val () = checkInt "flags 7" (7, #flags fb)

  (* ---- mvhd timescale + duration (version 0) ---- *)
  val () = section "mvhd timescale + duration"
  (* payload: fullbox(4) creation(4) modification(4) timescale(4) duration(4) ... *)
  val mvhdPayload =
    "\000\000\000\000"          (* version+flags *)
    ^ u32 0 ^ u32 0             (* creation, modification *)
    ^ u32 1000                  (* timescale *)
    ^ u32 5000                  (* duration *)
    ^ u32 0                     (* rate (partial trailing, fine) *)
  val mvhdBox = u32 (8 + String.size mvhdPayload) ^ "mvhd" ^ mvhdPayload
  val mvhdData = bytes mvhdBox
  val mv = M.mvhd mvhdData (hd (M.parse mvhdData))
  val () = checkBool "mvhd parsed" (true, Option.isSome mv)
  val () = checkInt "timescale 1000" (1000, #timescale (valOf mv))
  val () = checkInt "duration 5000" (5000, #duration (valOf mv))

  (* ---- movieDuration via moov/mvhd ---- *)
  val () = section "movieDuration"
  val moovWithMvhd =
    let val inner = u32 (8 + String.size mvhdPayload) ^ "mvhd" ^ mvhdPayload
    in u32 (8 + String.size inner) ^ "moov" ^ inner end
  val durData = bytes moovWithMvhd
  val dur = M.movieDuration durData (M.parse durData)
  val () = checkBool "duration parsed" (true, Option.isSome dur)
  val () = checkRealTol 1E~6 "5000/1000 = 5.0s" (5.0, valOf dur)

  (* ---- payload byte range ---- *)
  val () = section "payload slice"
  val pdata = bytes (u32 12 ^ "data" ^ "ABCD")
  val pb = hd (M.parse pdata)
  val pl = M.payload pdata pb
  val () = checkInt "payload length 4" (4, Word8Vector.length pl)
  val () = checkInt "payloadLength accessor 4" (4, M.payloadLength pb)
  val () = checkInt "payload[0] = 'A'" (Char.ord #"A", Word8.toInt (Word8Vector.sub (pl, 0)))

  (* ---- sizes that do not fit or do not match ---- *)
  val () = section "declared size beyond the data"
  fun big (name, s, i, size, len, declared) =
    let val v = bytes s
        val b = List.nth (M.parse v, i)
    in checkInt (name ^ ": size") (size, M.size b);
       checkInt (name ^ ": payloadLength") (len, M.payloadLength b);
       checkInt (name ^ ": payload") (len, Word8Vector.length (M.payload v b));
       checkString (name ^ ": declaredSize")
         (declared, LargeInt.toString (M.declaredSize v b))
    end
  val () = big ("size 2^31", "\128\000\000\000mdat", 0, 8, 0, "2147483648")
  val () = big ("size 2^32-1", "\255\255\255\255mdatAB", 0, 10, 2, "4294967295")
  val () = big ("size 2^31-1 after free", u32 8 ^ "free\127\255\255\255mdatA", 1, 9, 1, "2147483647")
  val () = big ("largesize 2^32", u32 1 ^ "mdat" ^ u32 1 ^ u32 0 ^ "ABC", 0, 19, 3, "4294967296")
  val () = big ("largesize 2^64-1", u32 1 ^ "mdat\255\255\255\255\255\255\255\255", 0, 16, 0, "18446744073709551615")
  val () = big ("largesize cut off", u32 1 ^ "mdatABCD", 0, 8, 0, "1")
  val () = big ("size below header", u32 4 ^ "free", 0, 8, 0, "4")
  val () = big ("size 0 to end of file", u32 0 ^ "mdatABCD", 0, 12, 4, "0")
  val () = big ("exact size", u32 12 ^ "mdatABCD", 0, 12, 4, "12")
  val zdata = bytes (u32 0 ^ "mdatABCD")
  val () = checkString "size 0 payload"
             ("ABCD", Byte.bytesToString (M.payload zdata (hd (M.parse zdata))))
  val zftyp = bytes (u32 0 ^ "ftypisom" ^ u32 1)
  val () = checkBool "size 0 ftyp"
             (true, Option.isSome (M.ftyp zftyp (hd (M.parse zftyp))))
  (* a child cannot reach past its parent *)
  val nested = bytes (u32 20 ^ "moov" ^ u32 100 ^ "freeABCD" ^ u32 8 ^ "mdat")
  val nestedBoxes = M.parse nested
  val () = checkInt "child clamped to parent" (12, sizeOf (hd (kidsOf (hd nestedBoxes))))
  val () = checkInt "sibling after parent" (2, List.length nestedBoxes)

  (* ---- header boxes too short for their fields ---- *)
  val () = section "short header boxes"
  fun mk kind s = u32 (8 + String.size s) ^ kind ^ s
  fun first s = let val v = bytes s in (v, hd (M.parse v)) end
  val zeros = u32 0 ^ u32 0 ^ u32 0 ^ u32 0 ^ u32 0 ^ u32 0 ^ u32 0 ^ u32 0 ^ u32 0
  fun v0 n = String.substring (zeros, 0, n)
  fun v1 n = "\001" ^ String.substring (zeros, 0, n - 1)
  fun need (kind, parsed, n0, n1) =
    let
      (* a sibling follows, so reading too far would not raise *)
      fun ok s = let val (v, b) = first (mk kind s ^ mk "free" zeros)
                 in parsed v b handle Subscript => true end
    in checkBool (kind ^ " v0 one byte short") (false, ok (v0 (n0 - 1)));
       checkBool (kind ^ " v0 just enough") (true, ok (v0 n0));
       checkBool (kind ^ " v1 one byte short") (false, ok (v1 (n1 - 1)));
       checkBool (kind ^ " v1 just enough") (true, ok (v1 n1))
    end
  val () = need ("mvhd", fn v => fn b => Option.isSome (M.mvhd v b), 20, 32)
  val () = need ("mdhd", fn v => fn b => Option.isSome (M.mdhd v b), 20, 32)
  val () = need ("tkhd", fn v => fn b => Option.isSome (M.tkhd v b), 24, 36)
  val () = checkBool "empty mvhd at end of file" (false, Option.isSome (M.mvhd moov (hd (kidsOf (hd mb)))))
  val () = checkBool "movieDuration of empty mvhd" (false, Option.isSome (M.movieDuration moov mb))
  val (sv, sb) = first (mk "hdlr" "\001\000\000" ^ mk "free" zeros)
  val () = checkBool "fullBox does not read the sibling"
             (true, (ignore (M.fullBox sv sb); false) handle Subscript => true)

  (* ---- fields of 2^31 and above ---- *)
  val () = section "large fields"
  val ones = "\255\255\255\255"
  fun str n = LargeInt.toString n
  (* the `int` version agrees where the values fit and is NONE where not *)
  fun agrees (narrowed, large) =
    case narrowed of
        SOME (a, b) => (LargeInt.fromInt a, LargeInt.fromInt b) = large
      | NONE => (ignore (LargeInt.toInt (#1 large), LargeInt.toInt (#2 large)); false)
                handle Overflow => true
  val (lv, lb) = first (mk "mvhd" (u32 0 ^ u32 0 ^ u32 0 ^ "\128\000\000\000" ^ ones))
  val {timescale = lt, duration = ld} = valOf (M.mvhdLarge lv lb)
  val () = checkString "mvhdLarge v0" ("2147483648/4294967295", str lt ^ "/" ^ str ld)
  val () = checkBool "mvhd v0"
             (true, agrees (Option.map (fn r => (#timescale r, #duration r)) (M.mvhd lv lb), (lt, ld)))
  val (dv, db) = first (mk "mdhd" ("\001\000\000\000" ^ u32 0 ^ u32 0 ^ u32 0 ^ u32 0 ^ u32 1000 ^ u32 1 ^ u32 2))
  val {timescale = dt, duration = dd} = valOf (M.mdhdLarge dv db)
  val () = checkString "mdhdLarge v1" ("1000/4294967298", str dt ^ "/" ^ str dd)
  val () = checkBool "mdhd v1"
             (true, agrees (Option.map (fn r => (#timescale r, #duration r)) (M.mdhd dv db), (dt, dd)))
  val (kv, kb) = first (mk "tkhd" ("\001\000\000\000" ^ u32 0 ^ u32 0 ^ u32 0 ^ u32 0 ^ ones ^ u32 0 ^ ones ^ ones))
  val {trackId = kt, duration = kd} = valOf (M.tkhdLarge kv kb)
  val () = checkString "tkhdLarge v1" ("4294967295/18446744073709551615", str kt ^ "/" ^ str kd)
  val () = checkBool "tkhd v1"
             (true, agrees (Option.map (fn r => (#trackId r, #duration r)) (M.tkhd kv kb), (kt, kd)))
  val (fv, fbx) = first (mk "ftyp" ("isom" ^ ones ^ "avc1"))
  val fl = valOf (M.ftypLarge fv fbx)
  val () = checkString "ftypLarge minor" ("4294967295", str (#minor fl))
  val () = checkStringList "ftypLarge brands" (["isom", "avc1"], #major fl :: #compatible fl)
  val () = checkBool "ftyp"
             (true, agrees (Option.map (fn r => (#minor r, 0)) (M.ftyp fv fbx), (#minor fl, 0)))

  (* ---- unknown duration ---- *)
  val () = section "unknown duration"
  fun seconds s = let val v = bytes (mk "moov" (mk "mvhd" s)) in M.movieDuration v (M.parse v) end
  fun dur0 d = seconds (u32 0 ^ u32 0 ^ u32 0 ^ u32 1000 ^ d)
  fun dur1 d = seconds ("\001\000\000\000" ^ u32 0 ^ u32 0 ^ u32 0 ^ u32 0 ^ u32 1000 ^ d)
  fun isDur (e, SOME r) = Real.abs (e - r) <= 1E~3 | isDur (_, NONE) = false
  val () = checkBool "v0 all ones" (false, Option.isSome (dur0 ones))
  val () = checkBool "v0 all ones but one" (true, isDur (4294967.294, dur0 "\255\255\255\254"))
  val () = checkBool "v1 all ones" (false, Option.isSome (dur1 (ones ^ ones)))
  val () = checkBool "v1 2^32-1 is a real duration" (true, isDur (4294967.295, dur1 (u32 0 ^ ones)))

  (* ---- path follows direct children ---- *)
  val () = section "path steps"
  fun offsetAt p boxes = case M.path p boxes of NONE => ~1 | SOME b => M.offset b
  val () = checkInt "does not skip a level" (~1, offsetAt ["moov","mdia"] tree)
  val () = checkInt "does not start below the top" (~1, offsetAt ["trak"] tree)
  val () = checkInt "single step" (0, offsetAt ["moov"] tree)
  val () = checkInt "empty path" (~1, offsetAt [] tree)
  val two = M.parse (bytes (mk "moov" (mk "trak" (mk "tkhd" "") ^ mk "trak" (mk "edts" "") ^ mk "trak" (mk "edts" ""))))
  val () = checkInt "tries later siblings" (32, offsetAt ["moov","trak","edts"] two)
  val () = checkInt "first match wins" (8, offsetAt ["moov","trak"] two)

  (* ---- toString smoke ---- *)
  val () = section "toString"
  val s = M.toString tree
  val () = checkBool "mentions moov" (true, String.isSubstring "moov" s)
  val () = checkBool "mentions mdia" (true, String.isSubstring "mdia" s)

in Harness.run () end end

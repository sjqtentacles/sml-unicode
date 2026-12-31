(* examples/demo.sml

   A small tour of `sml-unicode`. Built and run by `make example`. Prints the
   codepoints of a sample string, normalization examples, case mappings, a
   lossy decode of damaged input, and the grapheme clusters with their display
   widths. *)

fun hex cp =
  let
    val s = Int.fmt StringCvt.HEX cp
    val pad = if String.size s < 4 then CharVector.tabulate (4 - String.size s, fn _ => #"0") else ""
  in "U+" ^ pad ^ s end

fun intList xs = "[" ^ String.concatWith ", " (List.map hex xs) ^ "]"

fun line s = print (s ^ "\n")

val () = line "== sml-unicode demo =="
val () = line ""

(* The sample mixes ASCII, a precomposed accented letter, the euro sign,
   a CJK ideograph, and an emoji ZWJ family sequence. *)
val sample = "Cafe\204\129 \226\130\172 \228\184\173 \240\159\145\168\226\128\141\240\159\145\169"

val () = line ("sample bytes : " ^ Int.toString (String.size sample) ^ " bytes")

(* ---- codecs ---- *)
val cps = Unicode.decodeUtf8 sample
val () = line ("codepoints   : " ^ intList cps)
val () = line ("round-trips  : " ^ Bool.toString (Unicode.encodeUtf8 cps = sample))

val () = line ""

(* ---- normalization ---- *)
(* "Cafe" + combining acute (U+0065 U+0301) vs precomposed e-acute (U+00E9). *)
val composed   = [0x0043, 0x0061, 0x0066, 0x0065, 0x0301]   (* Cafe + combining *)
  val () = line "normalization of \"Cafe\204\129\" (Cafe + U+0301):"
val () = line ("  NFD : " ^ intList (Unicode.normalize Unicode.NFD composed))
val () = line ("  NFC : " ^ intList (Unicode.normalize Unicode.NFC composed))
val () = line ("  NFC collapses U+0065 U+0301 -> U+00E9: "
               ^ Bool.toString (Unicode.normalize Unicode.NFC composed
                                = [0x0043, 0x0061, 0x0066, 0x00E9]))

(* Compatibility forms also replace ligatures and the like; Hangul syllables
   split into jamo and back. *)
val () = line ("  NFKC of the fi ligature U+FB01 : " ^ intList (Unicode.normalize Unicode.NFKC [0xFB01]))
val () = line ("  NFD of Hangul U+D55C           : " ^ intList (Unicode.normalize Unicode.NFD [0xD55C]))
val () = line ("  is \"Cafe\" + U+0301 in NFC?     : "
               ^ Bool.toString (Unicode.isNormalized Unicode.NFC composed))

val () = line ""

(* ---- case folding ---- *)
val () = line ("caseFold(\"STRASSE\") -> "
               ^ Unicode.encodeUtf8 (Unicode.caseFold (Unicode.decodeUtf8 "STRASSE")))

(* ---- full case mappings ---- *)
val strasse = Unicode.decodeUtf8 "Stra\195\159e"
val odos = [0x039F, 0x0394, 0x039F, 0x03A3]            (* Greek "ODOS" in capitals *)
val () = line ("toUpper(\"Stra\195\159e\")  -> " ^ Unicode.encodeUtf8 (Unicode.toUpper strasse))
val () = line ("toLower(Greek ODOS) -> " ^ Unicode.encodeUtf8 (Unicode.toLower odos)
               ^ "  (the last sigma takes its final form)")
val () = line ("toTitle(\"it's here\") -> "
               ^ Unicode.encodeUtf8 (Unicode.toTitle (Unicode.decodeUtf8 "it's here")))
val () = line ("\"Stra\195\159e\" equals \"STRASSE\" without case: "
               ^ Bool.toString (Unicode.equalsCaseless (strasse, Unicode.decodeUtf8 "STRASSE")))

val () = line ""

(* ---- damaged input ---- *)
val damaged = "ok \226\130 then \255"
val () = line ("damaged input : first bad byte at offset "
               ^ (case Unicode.validateUtf8 damaged of
                    SOME i => Int.toString i
                  | NONE => "none"))
val () = line ("decoded anyway: " ^ Unicode.encodeUtf8 (Unicode.decodeUtf8Lossy damaged))

val () = line ""

(* ---- grapheme clusters + width ---- *)
val () = line "grapheme clusters (cluster : codepoints : width):"
val clusters = Unicode.graphemes sample
val () =
  List.app
    (fn g =>
       line ("  " ^ g ^ "  : " ^ intList (Unicode.decodeUtf8 g)
             ^ " : w=" ^ Int.toString (Unicode.stringWidth g)))
    clusters
val () = line ("total clusters : " ^ Int.toString (Unicode.graphemeCount sample))
val () = line ("total columns  : " ^ Int.toString (Unicode.stringWidth sample))
val () = line ("cluster starts : "
               ^ String.concatWith " " (List.map Int.toString (Unicode.graphemeBoundaries sample)))

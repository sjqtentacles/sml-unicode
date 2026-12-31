structure Tests =
struct

  open Unicode

  (* UTF-8 byte strings for the test vectors (SML \ddd decimal escapes).
       eacute   U+00E9  -> C3 A9
       euro     U+20AC  -> E2 82 AC
       grin     U+1F600 -> F0 9F 98 80
       acute    U+0301  -> CC 81   (combining acute accent)
       riA      U+1F1FA -> F0 9F 87 BA  (regional indicator U)
       riB      U+1F1F8 -> F0 9F 87 B8  (regional indicator S)
       zwj      U+200D  -> E2 80 8D
       man      U+1F468 -> F0 9F 91 A8
       woman    U+1F469 -> F0 9F 91 A9 *)
  val eacuteU8 = "\195\169"
  val euroU8   = "\226\130\172"
  val grinU8   = "\240\159\152\128"
  val acuteU8  = "\204\129"
  val flagU8   = "\240\159\135\186\240\159\135\184"
  val zwjSeqU8 = "\240\159\145\168\226\128\141\240\159\145\169"

  fun runAll () =
    let
      (* ---- UTF-8 codec ---- *)
      val () = Harness.section "UTF-8"
      val () = Harness.checkIntList "decode ASCII"
                 ([72,101,108,108,111], decodeUtf8 "Hello")
      val () = Harness.checkString "encode ASCII"
                 ("Hello", encodeUtf8 [72,101,108,108,111])
      val () = Harness.checkIntList "decode 2-byte (e-acute U+00E9)"
                 ([0x00E9], decodeUtf8 eacuteU8)
      val () = Harness.checkString "encode 2-byte (e-acute U+00E9)"
                 (eacuteU8, encodeUtf8 [0x00E9])
      val () = Harness.checkIntList "decode 3-byte (euro U+20AC)"
                 ([0x20AC], decodeUtf8 euroU8)
      val () = Harness.checkString "encode 3-byte (euro U+20AC)"
                 (euroU8, encodeUtf8 [0x20AC])
      val () = Harness.checkIntList "decode 4-byte (grin U+1F600)"
                 ([0x1F600], decodeUtf8 grinU8)
      val () = Harness.checkString "encode 4-byte (grin U+1F600)"
                 (grinU8, encodeUtf8 [0x1F600])
      val () = Harness.checkString "round-trip mixed"
                 ("Hello, \195\169\226\130\172\240\159\152\128!",
                  encodeUtf8 (decodeUtf8 "Hello, \195\169\226\130\172\240\159\152\128!"))
      val () = Harness.checkRaises "reject lone continuation byte"
                 (fn () => decodeUtf8 "\128")
      val () = Harness.checkRaises "reject truncated 2-byte"
                 (fn () => decodeUtf8 "\195")
      val () = Harness.checkRaises "reject truncated 3-byte"
                 (fn () => decodeUtf8 "\226\130")
      val () = Harness.checkRaises "reject surrogate on encode"
                 (fn () => encodeUtf8 [0xD800])

      (* ---- UTF-16 codec ---- *)
      val () = Harness.section "UTF-16"
      val () = Harness.checkIntList "decode BE BMP (A)"
                 ([0x0041], decodeUtf16 BE "\000\065")
      val () = Harness.checkString "encode BE BMP (A)"
                 ("\000\065", encodeUtf16 BE [0x0041])
      val () = Harness.checkIntList "decode LE BMP (A)"
                 ([0x0041], decodeUtf16 LE "\065\000")
      val () = Harness.checkIntList "decode BE surrogate pair (grin U+1F600)"
                 ([0x1F600], decodeUtf16 BE "\216\061\222\000")
      val () = Harness.checkString "encode BE surrogate pair (grin U+1F600)"
                 ("\216\061\222\000", encodeUtf16 BE [0x1F600])
      val () = Harness.checkIntList "decode LE surrogate pair (grin U+1F600)"
                 ([0x1F600], decodeUtf16 LE "\061\216\000\222")
      val () = Harness.checkString "encode LE surrogate pair (grin U+1F600)"
                 ("\061\216\000\222", encodeUtf16 LE [0x1F600])
      val () = Harness.checkRaises "reject odd-length UTF-16"
                 (fn () => decodeUtf16 BE "\000")
      val () = Harness.checkRaises "reject unpaired high surrogate"
                 (fn () => decodeUtf16 BE "\216\061\000\065")

      (* ---- Normalization ---- *)
      val () = Harness.section "Normalization"
      (* e-acute: precomposed U+00E9 vs composed sequence U+0065 U+0301 *)
      val () = Harness.checkIntList "NFD of precomposed e-acute"
                 ([0x0065, 0x0301], normalize NFD [0x00E9])
      val () = Harness.checkIntList "NFD of decomposed e-acute is stable"
                 ([0x0065, 0x0301], normalize NFD [0x0065, 0x0301])
      val () = Harness.checkIntList "NFC of decomposed e-acute"
                 ([0x00E9], normalize NFC [0x0065, 0x0301])
      val () = Harness.checkIntList "NFC of precomposed e-acute is stable"
                 ([0x00E9], normalize NFC [0x00E9])
      val () = Harness.checkIntList "NFD agrees for both spellings"
                 (normalize NFD [0x00E9], normalize NFD [0x0065, 0x0301])
      val () = Harness.checkIntList "NFC agrees for both spellings"
                 (normalize NFC [0x00E9], normalize NFC [0x0065, 0x0301])
      (* canonical ordering: acute (ccc 230) after dot-below (ccc 220) *)
      val () = Harness.checkIntList "canonical reorder of combining marks"
                 ([0x0071, 0x0323, 0x0301], normalize NFD [0x0071, 0x0301, 0x0323])
      val () = Harness.checkIntList "NFC idempotent on reordered marks"
                 (normalize NFC [0x0071, 0x0301, 0x0323],
                  normalize NFC (normalize NFC [0x0071, 0x0301, 0x0323]))
      (* idempotence NFC(NFD(x)) = NFC(x) across the set *)
      val () = Harness.checkIntList "NFC(NFD(e-acute)) = NFC(e-acute)"
                 (normalize NFC [0x00E9], normalize NFC (normalize NFD [0x00E9]))
      val () = Harness.checkIntList "NFD idempotent"
                 (normalize NFD [0x00C0, 0x00E9],
                  normalize NFD (normalize NFD [0x00C0, 0x00E9]))

      (* ---- Case folding ---- *)
      val () = Harness.section "Case folding"
      val () = Harness.checkIntList "fold ASCII uppercase"
                 ([0x0061], caseFold [0x0041])
      val () = Harness.checkIntList "fold STRASSE -> strasse"
                 ([0x73,0x74,0x72,0x61,0x73,0x73,0x65],
                  caseFold [0x53,0x54,0x52,0x41,0x53,0x53,0x45])
      val () = Harness.checkIntList "fold Greek capital sigma -> small sigma"
                 ([0x03C3], caseFold [0x03A3])
      val () = Harness.checkIntList "fold leaves lowercase unchanged"
                 ([0x0061,0x0062,0x0063], caseFold [0x0061,0x0062,0x0063])

      (* ---- Grapheme segmentation ---- *)
      val () = Harness.section "Graphemes"
      val () = Harness.checkStringList "plain ASCII splits per char"
                 (["a","b","c"], graphemes "abc")
      val () = Harness.checkStringList "base + combining is one cluster"
                 (["a" ^ acuteU8], graphemes ("a" ^ acuteU8))
      val () = Harness.checkInt "regional-indicator flag is one cluster"
                 (1, List.length (graphemes flagU8))
      val () = Harness.checkInt "emoji ZWJ sequence is one cluster"
                 (1, List.length (graphemes zwjSeqU8))
      val () = Harness.checkInt "grin emoji alone is one cluster"
                 (1, List.length (graphemes grinU8))
      val () = Harness.checkStringList "CRLF stays together"
                 (["\013\010"], graphemes "\013\010")
      val () = Harness.checkInt "mixed string cluster count"
                 (4, List.length (graphemes ("a" ^ acuteU8 ^ "b" ^ euroU8 ^ flagU8)))

      (* ---- Width ---- *)
      val () = Harness.section "Width"
      val () = Harness.checkInt "ASCII width 1" (1, width 0x0061)
      val () = Harness.checkInt "combining mark width 0" (0, width 0x0301)
      val () = Harness.checkInt "zero-width joiner width 0" (0, width 0x200D)
      val () = Harness.checkInt "CJK ideograph width 2" (2, width 0x4E2D)
      val () = Harness.checkInt "hiragana width 2" (2, width 0x3042)
      val () = Harness.checkInt "fullwidth A width 2" (2, width 0xFF21)
      val () = Harness.checkInt "emoji width 2" (2, width 0x1F600)
      val () = Harness.checkInt "latin-1 letter width 1" (1, width 0x00E9)

      (* ---- Real UCD data ---- *)
      val () = Harness.section "Canonical ordering of equal classes"
      val () = Harness.checkIntList "NFD keeps two equal-class marks in order"
                 ([0x61, 0x301, 0x300], normalize NFD [0x61, 0x301, 0x300])
      val () = Harness.checkIntList "NFC composes with the first of them"
                 ([0xE1, 0x300], normalize NFC [0x61, 0x301, 0x300])
      val () = Harness.checkIntList "NFD keeps three equal-class marks in order"
                 ([0x71, 0x308, 0x301, 0x300], normalize NFD [0x71, 0x308, 0x301, 0x300])
      val () = Harness.checkIntList "equal classes around a lower one"
                 ([0x71, 0x323, 0x301, 0x300], normalize NFD [0x71, 0x301, 0x323, 0x300])
      val () = Harness.checkIntList "NFD idempotent on equal-class marks"
                 ([0x71, 0x301, 0x300],
                  normalize NFD (normalize NFD [0x71, 0x301, 0x300]))

      val () = Harness.section "Normalization beyond Latin-1"
      val () = Harness.checkIntList "NFD orders the horn before the acute"
                 ([0x6F, 0x31B, 0x301], normalize NFD [0x6F, 0x301, 0x31B])
      val () = Harness.checkIntList "NFC o + acute + horn"
                 ([0x1EDB], normalize NFC [0x6F, 0x301, 0x31B])
      val () = Harness.checkIntList "NFD of a two-step decomposition"
                 ([0x6F, 0x31B, 0x301], normalize NFD [0x1EDB])
      val () = Harness.checkIntList "NFC of a singleton (angstrom sign)"
                 ([0xC5], normalize NFC [0x212B])
      val () = Harness.checkIntList "NFC leaves a composition exclusion apart"
                 ([0x915, 0x93C], normalize NFC [0x958])
      val () = Harness.checkIntList "NFC leaves a non-starter decomposition apart"
                 ([0x308, 0x301], normalize NFC [0x344])
      val () = Harness.checkIntList "NFC of two starters (Bengali O)"
                 ([0x9CB], normalize NFC [0x9C7, 0x9BE])
      val () = Harness.checkIntList "supplementary plane"
                 ([0x11099, 0x110BA], normalize NFD [0x1109A])
      val () = Harness.checkIntList "Hebrew points are reordered"
                 ([0x5D0, 0x5B7, 0x5BC], normalize NFD [0x5D0, 0x5BC, 0x5B7])

      val () = Harness.section "Graphemes beyond Latin"
      (* clusters as codepoint counts *)
      fun sizes cps =
        List.map (List.length o decodeUtf8) (graphemes (encodeUtf8 cps))
      val () = Harness.checkStringList "Thai vowel mark"
                 (["\224\184\129\224\184\177"], graphemes "\224\184\129\224\184\177")
      val () = Harness.checkIntList "Hebrew point U+05BF" ([2], sizes [0x5D1, 0x5BF])
      val () = Harness.checkIntList "Arabic U+0670" ([2], sizes [0x631, 0x670])
      val () = Harness.checkIntList "GB9a Devanagari vowel sign"
                 ([2, 1], sizes [0x915, 0x93F, 0x61])
      val () = Harness.checkIntList "GB9b prepended Arabic number sign"
                 ([1, 2], sizes [0x61, 0x600, 0x661])
      val () = Harness.checkIntList "GB9b not before a control" ([1, 1], sizes [0x600, 0xA])
      val () = Harness.checkIntList "GB9c conjunct" ([3], sizes [0x915, 0x94D, 0x937])
      val () = Harness.checkIntList "GB9c conjunct with ZWJ and nukta"
                 ([5], sizes [0x915, 0x93C, 0x94D, 0x200D, 0x937])
      val () = Harness.checkIntList "GB9c broken by ZWNJ"
                 ([3, 1], sizes [0x915, 0x94D, 0x200C, 0x937])
      val () = Harness.checkIntList "GB9c needs a linker" ([2, 1], sizes [0x915, 0x93C, 0x937])
      val () = Harness.checkIntList "GB9c needs a first consonant" ([2, 1], sizes [0x61, 0x94D, 0x937])
      val () = Harness.checkIntList "soft hyphen is a control" ([1, 1, 1], sizes [0x61, 0xAD, 0x301])
      val () = Harness.checkIntList "plain arrows are not pictographs"
                 ([2, 1], sizes [0x2190, 0x200D, 0x2190])
      val () = Harness.checkIntList "pictograph arrows are"
                 ([3], sizes [0x2194, 0x200D, 0x2194])
      val () = Harness.checkIntList "skin tone then ZWJ"
                 ([5, 1], sizes [0x1F468, 0x1F3FB, 0x200D, 0x1F469, 0x1F3FB, 0x1F469])
      val () = Harness.checkIntList "three regional indicators"
                 ([2, 1], sizes [0x1F1FA, 0x1F1F8, 0x1F1FA])
      val () = Harness.checkIntList "Hangul L V T, LV T, LVT L"
                 ([3, 2, 1, 1], sizes [0x1100, 0x1161, 0x11A8, 0xAC00, 0x11A8, 0xAC01, 0x1100])

      val () = Harness.section "Not codepoints"
      val () = Harness.checkIntList "NFC leaves any int alone"
                 ([2147483647, 0x301, ~5, 0x301],
                  normalize NFC [2147483647, 0x301, ~5, 0x301] handle Overflow => [])

      val () = Harness.section "Width by property"
      fun widths cps = List.map width cps
      val () = Harness.checkIntList "wide BMP emoji"
                 ([2, 2, 2, 2, 2], widths [0x231A, 0x23E9, 0x2614, 0x26A1, 0x2705])
      val () = Harness.checkIntList "narrow neighbours"
                 ([1, 1, 1], widths [0x2704, 0x2706, 0x1F321])
      val () = Harness.checkIntList "marks"
                 ([0, 0, 0, 0], widths [0xE31, 0x3099, 0x309A, 0x5BF])
      val () = Harness.checkIntList "conjoining jamo"
                 ([2, 2, 0, 0, 0], widths [0x1100, 0x115F, 0x1160, 0x11A8, 0x11FF])
      val () = Harness.checkIntList "format characters, soft hyphen"
                 ([0, 0, 0, 1], widths [0x200B, 0x200E, 0xFEFF, 0xAD])
      val () = Harness.checkIntList "range edges"
                 ([2, 2, 2, 1, 2, 1], widths [0x4DBF, 0x4DC0, 0xAC00, 0xD7A4, 0x3FFFD, 0x3FFFE])
      val () = Harness.checkIntList "outside Unicode" ([1, 1], widths [~1, 0x110000])
    in
      ()
    end

  (* ================================================================= *)
  (* Tests added with the codec variants, Hangul, the compatibility      *)
  (* forms, the case mappings and the string-level functions.            *)
  (* ================================================================= *)

  (* the message of the Malformed that f raises, or a note that it did not *)
  fun malformed f =
    (ignore (f ()); "no exception")
    handle Malformed m => m
         | e => "other exception: " ^ exnName e

  fun checkMalformed name (expected, f) =
    Harness.checkString name (expected, malformed f)

  (* ---- an FNV-1a hash of int lists, to compare long outputs with the ---- *)
  (* ---- reference values printed by tools/reference-checksums.py      ---- *)
  val fnv0 : Word32.word = 0wx811C9DC5
  fun mix (x, h) = Word32.* (Word32.xorb (h, Word32.fromInt x), 0wx01000193)
  fun hashList (xs, h) = mix (0x110000, List.foldl mix h xs)
  fun hex h = Word32.fmt StringCvt.HEX h

  (* ---- the same pseudo-random sequences as the reference script ---- *)
  fun rnd x = Word32.+ (Word32.* (x, 0w1664525), 0w1013904223)
  fun pick x = Word32.toInt (Word32.>> (x, 0w16))

  fun randomSeq (pool, x, longest) =
    let
      val x = rnd x
      fun go (0, x, acc) = (List.rev acc, x)
        | go (k, x, acc) =
            let
              val x = rnd x
              val (lo, hi) = Vector.sub (pool, pick x mod Vector.length pool)
              val x = rnd x
            in go (k - 1, x, (lo + pick x mod (hi - lo + 1)) :: acc) end
    in go (1 + pick x mod longest, x, []) end

  (* fold f over `count` sequences drawn from the pool *)
  fun overSequences (pool, count, longest) f init =
    let
      fun go (0, _, acc) = acc
        | go (k, x, acc) =
            let val (seq, x) = randomSeq (pool, x, longest)
            in go (k - 1, x, f (seq, acc)) end
    in go (count, 0w1, init) end

  val normPool = Vector.fromList
    [(0x41, 0x7A), (0xC0, 0x17F), (0x300, 0x36F), (0x300, 0x36F),
     (0x1100, 0x11FF), (0xAC00, 0xD7A3), (0x1E00, 0x1EFF),
     (0x900, 0x97F), (0x3040, 0x30FF), (0xFB00, 0xFB4F),
     (0xFF00, 0xFFEF), (0x1D150, 0x1D1C0), (0x2000, 0x206F),
     (0x5B0, 0x5C7), (0x1F00, 0x1FFF), (0x1161, 0x1175),
     (0x11A8, 0x11C2), (0x1100, 0x1112)]

  val casePool = Vector.fromList
    [(0x41, 0x5A), (0x61, 0x7A), (0x20, 0x2F), (0x3A3, 0x3A3),
     (0x3A3, 0x3A3), (0x391, 0x3C9), (0x300, 0x30F), (0xDF, 0xDF),
     (0x130, 0x131), (0x2B0, 0x2C1), (0x345, 0x345), (0x1F80, 0x1FFF),
     (0xFB00, 0xFB06), (0x10400, 0x1044F), (0xAD, 0xAD), (0x27, 0x27),
     (0x2019, 0x2019), (0x1C4, 0x1CC), (0x13A0, 0x13FF), (0xAB70, 0xABBF)]

  (* mostly combining marks, of many classes *)
  val markPool = Vector.fromList
    [(0x300, 0x36F), (0x591, 0x5C7), (0x64B, 0x65F), (0x1DC0, 0x1DFF),
     (0x20D0, 0x20F0), (0x300, 0x36F), (0x61, 0x7A)]

  val bytePool = Vector.fromList
    [(0x00, 0x7F), (0x80, 0xBF), (0x80, 0xBF), (0xC0, 0xC2), (0xC2, 0xDF),
     (0xE0, 0xE0), (0xE1, 0xEC), (0xED, 0xED), (0xEE, 0xEF),
     (0xF0, 0xF0), (0xF1, 0xF3), (0xF4, 0xF4), (0xF5, 0xFF),
     (0x80, 0x8F), (0x90, 0x9F), (0xA0, 0xBF)]

  (* clusters that matter to the break rules *)
  val clusterPool = Vector.fromList
    [(0x61, 0x63), (0xD, 0xD), (0xA, 0xA), (0x300, 0x301), (0x200D, 0x200D),
     (0x200C, 0x200C), (0x1F1E6, 0x1F1E9), (0x1F1E6, 0x1F1E9), (0x1100, 0x1101),
     (0x1161, 0x1162), (0x11A8, 0x11A9), (0xAC00, 0xAC01), (0x915, 0x915),
     (0x94D, 0x94D), (0x93C, 0x93C), (0x93F, 0x93F), (0x600, 0x600),
     (0x1F468, 0x1F469), (0x1F3FB, 0x1F3FC), (0xFE0F, 0xFE0F), (0x2764, 0x2764),
     (0xAD, 0xAD), (0x4E2D, 0x4E2D), (0xE31, 0xE31)]

  fun isSurrogate cp = cp >= 0xD800 andalso cp <= 0xDFFF

  (* fold f over lo..hi *)
  fun upto (lo, hi) f init =
    let fun go (i, acc) = if i > hi then acc else go (i + 1, f (i, acc))
    in go (lo, init) end

  fun bytes xs = String.implode (List.map Char.chr xs)

  fun runMore () =
    let
      (* ---- every way the codecs can refuse ---- *)
      val () = Harness.section "UTF-8 rejections"
      val () = checkMalformed "lone continuation byte"
                 ("unexpected continuation byte", fn () => decodeUtf8 "a\128")
      val () = checkMalformed "second byte is not a continuation"
                 ("expected continuation byte", fn () => decodeUtf8 "\195\040")
      val () = checkMalformed "third byte is not a continuation"
                 ("expected continuation byte", fn () => decodeUtf8 "\226\130\040")
      val () = checkMalformed "fourth byte is not a continuation"
                 ("expected continuation byte", fn () => decodeUtf8 "\240\159\152\040")
      val () = checkMalformed "overlong NUL, 2 bytes"
                 ("overlong 2-byte sequence", fn () => decodeUtf8 "\192\128")
      val () = checkMalformed "overlong slash, 2 bytes"
                 ("overlong 2-byte sequence", fn () => decodeUtf8 "\193\175")
      val () = checkMalformed "truncated 2-byte"
                 ("truncated 2-byte sequence", fn () => decodeUtf8 "ab\195")
      val () = checkMalformed "overlong 3 bytes"
                 ("overlong 3-byte sequence", fn () => decodeUtf8 "\224\128\128")
      val () = checkMalformed "overlong 3 bytes, the largest"
                 ("overlong 3-byte sequence", fn () => decodeUtf8 "\224\159\191")
      val () = checkMalformed "surrogate U+D800"
                 ("surrogate codepoint", fn () => decodeUtf8 "\237\160\128")
      val () = checkMalformed "surrogate U+DFFF"
                 ("surrogate codepoint", fn () => decodeUtf8 "\237\191\191")
      val () = checkMalformed "truncated 3-byte"
                 ("truncated 3-byte sequence", fn () => decodeUtf8 "\226\130")
      val () = checkMalformed "overlong 4 bytes"
                 ("overlong 4-byte sequence", fn () => decodeUtf8 "\240\128\128\128")
      val () = checkMalformed "overlong 4 bytes, the largest"
                 ("overlong 4-byte sequence", fn () => decodeUtf8 "\240\143\191\191")
      val () = checkMalformed "above U+10FFFF"
                 ("codepoint out of range", fn () => decodeUtf8 "\244\144\128\128")
      val () = checkMalformed "lead byte F5"
                 ("codepoint out of range", fn () => decodeUtf8 "\245\128\128\128")
      val () = checkMalformed "truncated 4-byte"
                 ("truncated 4-byte sequence", fn () => decodeUtf8 "\240\159\152")
      val () = checkMalformed "lead byte F8"
                 ("invalid leading byte", fn () => decodeUtf8 "\248\136\128\128\128")
      val () = checkMalformed "lead byte FF"
                 ("invalid leading byte", fn () => decodeUtf8 "\255")
      val () = checkMalformed "encode U+110000"
                 ("not a Unicode scalar value", fn () => encodeUtf8 [0x110000])
      val () = checkMalformed "encode a negative number"
                 ("not a Unicode scalar value", fn () => encodeUtf8 [~1])
      val () = checkMalformed "encode U+DFFF"
                 ("not a Unicode scalar value", fn () => encodeUtf8 [0x41, 0xDFFF])

      val () = Harness.section "UTF-16 rejections"
      val () = checkMalformed "odd length"
                 ("odd-length UTF-16 byte string", fn () => decodeUtf16 LE "\065\000\066")
      val () = checkMalformed "high surrogate, then not a low one"
                 ("unpaired high surrogate", fn () => decodeUtf16 BE "\216\061\000\065")
      val () = checkMalformed "two high surrogates"
                 ("unpaired high surrogate", fn () => decodeUtf16 BE "\216\061\216\061")
      val () = checkMalformed "high surrogate at the end"
                 ("unpaired high surrogate", fn () => decodeUtf16 BE "\000\065\216\061")
      val () = checkMalformed "high surrogate at the end, little endian"
                 ("unpaired high surrogate", fn () => decodeUtf16 LE "\061\216")
      val () = checkMalformed "low surrogate first"
                 ("unpaired low surrogate", fn () => decodeUtf16 BE "\222\000\216\061")
      val () = checkMalformed "low surrogate alone"
                 ("unpaired low surrogate", fn () => decodeUtf16 LE "\000\220")
      val () = checkMalformed "encode U+D800"
                 ("not a Unicode scalar value", fn () => encodeUtf16 BE [0xD800])
      val () = checkMalformed "encode U+110000 as UTF-16"
                 ("not a Unicode scalar value", fn () => encodeUtf16 LE [0x110000])
      val () = checkMalformed "encode a negative number as UTF-16"
                 ("not a Unicode scalar value", fn () => encodeUtf16 BE [~1])

      (* ---- the first and last scalar value of each encoded length ---- *)
      val () = Harness.section "Boundary scalar values"
      val utf8Edges =
        [(0x0, "\000"), (0x7F, "\127"), (0x80, "\194\128"), (0x7FF, "\223\191"),
         (0x800, "\224\160\128"), (0xD7FF, "\237\159\191"),
         (0xE000, "\238\128\128"), (0xFFFF, "\239\191\191"),
         (0x10000, "\240\144\128\128"), (0x10FFFF, "\244\143\191\191")]
      val () = Harness.checkStringList "UTF-8 encode"
                 (List.map #2 utf8Edges, List.map (fn (cp, _) => encodeUtf8 [cp]) utf8Edges)
      val () = Harness.checkIntList "UTF-8 decode"
                 (List.map #1 utf8Edges,
                  List.concat (List.map (fn (_, s) => decodeUtf8 s) utf8Edges))
      val () = Harness.checkIntList "UTF-8 decode, all in one string"
                 (List.map #1 utf8Edges, decodeUtf8 (String.concat (List.map #2 utf8Edges)))
      val utf16Edges =
        [(0x0, "\000\000"), (0x7F, "\000\127"), (0x80, "\000\128"),
         (0x7FF, "\007\255"), (0x800, "\008\000"), (0xD7FF, "\215\255"),
         (0xE000, "\224\000"), (0xFFFF, "\255\255"),
         (0x10000, "\216\000\220\000"), (0x10FFFF, "\219\255\223\255")]
      (* swap the two bytes of every unit *)
      fun swap s =
        let fun go (a :: b :: r) = b :: a :: go r | go r = r
        in String.implode (go (String.explode s)) end
      val () = Harness.checkStringList "UTF-16 BE encode"
                 (List.map #2 utf16Edges,
                  List.map (fn (cp, _) => encodeUtf16 BE [cp]) utf16Edges)
      val () = Harness.checkStringList "UTF-16 LE encode"
                 (List.map (swap o #2) utf16Edges,
                  List.map (fn (cp, _) => encodeUtf16 LE [cp]) utf16Edges)
      val () = Harness.checkIntList "UTF-16 BE decode"
                 (List.map #1 utf16Edges,
                  decodeUtf16 BE (String.concat (List.map #2 utf16Edges)))
      val () = Harness.checkIntList "UTF-16 LE decode"
                 (List.map #1 utf16Edges,
                  decodeUtf16 LE (String.concat (List.map (swap o #2) utf16Edges)))
      val () = Harness.checkStringList "empty input, every codec"
                 (["", "", "", "", ""],
                  [encodeUtf8 [], encodeUtf16 BE [], encodeUtf16 LE [],
                   encodeUtf32 BE [], encodeUtf32 LE []])
      val () = Harness.checkInt "empty input decodes to nothing"
                 (0, List.length (decodeUtf8 "" @ decodeUtf16 BE "" @ decodeUtf16 LE ""
                                  @ decodeUtf32 BE "" @ decodeUtf32 LE ""))

      (* ---- all 1,112,064 scalar values, one plane at a time ---- *)
      val () = Harness.section "Round trip of every scalar value"
      fun plane p =
        List.filter (not o isSurrogate) (List.tabulate (0x10000, fn i => p * 0x10000 + i))
      (* (scalars seen, planes that failed) *)
      fun roundTrips codec =
        upto (0, 16)
          (fn (p, (seen, bad)) =>
             let val cps = plane p
             in (seen + List.length cps, if codec cps = cps then bad else bad + 1) end)
          (0, 0)
      fun checkTrip name codec =
        let val (seen, bad) = roundTrips codec
        in Harness.checkIntList name ([1112064, 0], [seen, bad]) end
      val () = checkTrip "UTF-8" (decodeUtf8 o encodeUtf8)
      val () = checkTrip "UTF-16 BE" (decodeUtf16 BE o encodeUtf16 BE)
      val () = checkTrip "UTF-16 LE" (decodeUtf16 LE o encodeUtf16 LE)
      val () = checkTrip "UTF-32 BE" (decodeUtf32 BE o encodeUtf32 BE)
      val () = checkTrip "UTF-32 LE" (decodeUtf32 LE o encodeUtf32 LE)
      val () = checkTrip "UTF-8 through foldUtf8"
                 (fn cps => List.rev (foldUtf8 (op ::) [] (encodeUtf8 cps)))
      val () = checkTrip "UTF-8 through the lossy decoder" (decodeUtf8Lossy o encodeUtf8)
      val () = checkTrip "UTF-8 through the chunked decoder, 3 bytes at a time"
                 (fn cps =>
                    let
                      val s = encodeUtf8 cps
                      val n = String.size s
                      fun go (i, d, acc) =
                        if i >= n then (Decoder.finish d; List.concat (List.rev acc))
                        else
                          let val (out, d) =
                                Decoder.feed (d, String.substring (s, i, Int.min (3, n - i)))
                          in go (i + 3, d, out :: acc) end
                    in go (0, Decoder.start, []) end)
      val () = Harness.checkInt "encoded sizes add up"
                 (* 128 + 2 * 1920 + 3 * 61440 + 4 * 1048576 *)
                 (4382592, upto (0, 16) (fn (p, k) => k + String.size (encodeUtf8 (plane p))) 0)
      val () = Harness.checkInt "utf8Length of every plane"
                 (1112064, upto (0, 16) (fn (p, k) => k + utf8Length (encodeUtf8 (plane p))) 0)

      (* ---- exact clusters where the first tests count them ---- *)
      val () = Harness.section "Exact clusters"
      val () = Harness.checkStringList "regional-indicator flag" ([flagU8], graphemes flagU8)
      val () = Harness.checkStringList "emoji ZWJ sequence" ([zwjSeqU8], graphemes zwjSeqU8)
      val () = Harness.checkStringList "grin emoji" ([grinU8], graphemes grinU8)
      val () = Harness.checkStringList "mixed string"
                 (["a" ^ acuteU8, "b", euroU8, flagU8],
                  graphemes ("a" ^ acuteU8 ^ "b" ^ euroU8 ^ flagU8))
      val () = Harness.checkStringList "two flags" ([flagU8, flagU8], graphemes (flagU8 ^ flagU8))
      val () = Harness.checkStringList "empty string" ([], graphemes "")
      val () = Harness.checkStringList "LF CR is two clusters"
                 (["\010", "\013"], graphemes "\010\013")
      val () = checkMalformed "graphemes of invalid UTF-8"
                 ("unexpected continuation byte", fn () => graphemes "a\128")

      (* ---- decodeUtf8Result, validateUtf8 ---- *)
      val () = Harness.section "UTF-8 results and validation"
      fun showResult (Ok cps) = "Ok " ^ String.concatWith "," (List.map Int.toString cps)
        | showResult (Err {offset, reason}) = "Err " ^ Int.toString offset ^ " " ^ reason
      val () = Harness.checkString "Ok" ("Ok 233,8364,128512",
                 showResult (decodeUtf8Result (eacuteU8 ^ euroU8 ^ grinU8)))
      val () = Harness.checkString "Ok, empty" ("Ok ", showResult (decodeUtf8Result ""))
      val () = Harness.checkString "Err at the bad byte"
                 ("Err 2 unexpected continuation byte", showResult (decodeUtf8Result "ab\128c"))
      val () = Harness.checkString "Err at the start of a truncated sequence"
                 ("Err 1 truncated 3-byte sequence", showResult (decodeUtf8Result "a\226\130"))
      val () = Harness.checkString "Err at the lead byte, not at the bad second byte"
                 ("Err 3 expected continuation byte",
                  showResult (decodeUtf8Result (euroU8 ^ "\226\040\161")))
      val () = Harness.checkString "Err for a surrogate"
                 ("Err 0 surrogate codepoint", showResult (decodeUtf8Result "\237\160\128"))
      val () = Harness.checkBool "validate: valid" (true, validateUtf8 "Hello, \195\169" = NONE)
      val () = Harness.checkBool "validate: empty" (true, validateUtf8 "" = NONE)
      val () = Harness.checkBool "validate: offset of the error"
                 (true, validateUtf8 "ab\128c" = SOME 2)
      val () = Harness.checkBool "validate: the first of two errors"
                 (true, validateUtf8 (euroU8 ^ "\255" ^ "\128") = SOME 3)
      val () = Harness.checkBool "validate: truncated at the end"
                 (true, validateUtf8 (grinU8 ^ "\240\159\152") = SOME 4)
      val () = Harness.checkBool "validate: overlong" (true, validateUtf8 "\192\128" = SOME 0)

      (* the result agrees with decodeUtf8, value or message, on every string
         of one or two bytes and on 40,000 random ones *)
      fun agrees s =
        case decodeUtf8Result s of
          Ok cps => (decodeUtf8 s = cps handle Malformed _ => false)
                    andalso validateUtf8 s = NONE
        | Err {offset, reason} =>
            malformed (fn () => decodeUtf8 s) = reason
            andalso validateUtf8 s = SOME offset
            (* everything before the offset is valid on its own *)
            andalso validateUtf8 (String.substring (s, 0, offset)) = NONE
      (* hash of the lossy decoding and of 1 + the offset of the first error *)
      fun lossyHash (s, h) =
        mix (case validateUtf8 s of NONE => 0 | SOME i => i + 1,
             hashList (decodeUtf8Lossy s, h))
      fun shortStrings f init =
        upto (0, 255)
          (fn (a, acc) =>
             upto (0, 255) (fn (b, acc) => f (bytes [a, b], acc)) (f (bytes [a], acc)))
          init
      val () = Harness.checkInt "disagreements with decodeUtf8, 1 and 2 bytes"
                 (0, shortStrings (fn (s, k) => if agrees s then k else k + 1) 0)
      val () = Harness.checkInt "disagreements with decodeUtf8, random bytes"
                 (0, overSequences (bytePool, 40000, 8)
                       (fn (seq, k) => if agrees (bytes seq) then k else k + 1) 0)

      (* ---- decodeUtf8Lossy ---- *)
      val () = Harness.section "Lossy UTF-8"
      val r = 0xFFFD
      val () = Harness.checkIntList "valid input is decoded as it is"
                 ([0x48, 0xE9, 0x20AC, 0x1F600], decodeUtf8Lossy ("H" ^ eacuteU8 ^ euroU8 ^ grinU8))
      val () = Harness.checkIntList "empty" ([], decodeUtf8Lossy "")
      (* the examples of the Unicode Standard, section 3.9 *)
      val () = Harness.checkIntList "maximal subparts (the definition's example)"
                 ([0x61, r, r, r, 0x62, r, 0x63, r, r, 0x64],
                  decodeUtf8Lossy (bytes [0x61, 0xF1, 0x80, 0x80, 0xE1, 0x80, 0xC2, 0x62,
                                          0x80, 0x63, 0x80, 0xBF, 0x64]))
      val () = Harness.checkIntList "non-shortest forms (Table 3-8)"
                 ([r, r, r, r, r, r, r, r, 0x41],
                  decodeUtf8Lossy (bytes [0xC0, 0xAF, 0xE0, 0x80, 0xBF, 0xF0, 0x81, 0x82, 0x41]))
      val () = Harness.checkIntList "surrogates (Table 3-9)"
                 ([r, r, r, r, r, r, r, r, 0x41],
                  decodeUtf8Lossy (bytes [0xED, 0xA0, 0x80, 0xED, 0xBF, 0xBF, 0xED, 0xAF, 0x41]))
      val () = Harness.checkIntList "other ill-formed sequences (Table 3-10)"
                 ([r, r, r, r, r, 0x41, r, r, 0x42],
                  decodeUtf8Lossy (bytes [0xF4, 0x91, 0x92, 0x93, 0xFF, 0x41, 0x80, 0xBF, 0x42]))
      val () = Harness.checkIntList "truncated sequences (Table 3-11)"
                 ([r, r, r, r, 0x41],
                  decodeUtf8Lossy (bytes [0xE1, 0x80, 0xE2, 0xF0, 0x91, 0x92, 0xF1, 0xBF, 0x41]))
      val () = Harness.checkIntList "truncated at the end is one replacement"
                 ([0x61, r], decodeUtf8Lossy "a\240\159\152")
      val () = Harness.checkString "matches Python on every string of 1 and 2 bytes"
                 ("BA334A05", hex (shortStrings lossyHash fnv0))
      val () = Harness.checkString "matches Python on 40,000 random byte strings"
                 ("6ACD280", hex (overSequences (bytePool, 40000, 8)
                                    (fn (seq, h) => lossyHash (bytes seq, h)) fnv0))

      (* ---- foldUtf8, utf8Length ---- *)
      val () = Harness.section "foldUtf8 and utf8Length"
      val mixed = "Hello, \195\169\226\130\172\240\159\152\128!"
      val () = Harness.checkIntList "fold visits codepoints first to last"
                 (decodeUtf8 mixed, List.rev (foldUtf8 (op ::) [] mixed))
      val () = Harness.checkInt "fold of the empty string is the initial value"
                 (42, foldUtf8 (fn (cp, k) => k + cp) 42 "")
      val () = Harness.checkInt "fold as a sum" (0x41 + 0xE9 + 0x20AC,
                 foldUtf8 (op +) 0 ("A" ^ eacuteU8 ^ euroU8))
      val () = checkMalformed "fold raises on bad input"
                 ("truncated 2-byte sequence", fn () => foldUtf8 (op +) 0 "ab\195")
      val () = Harness.checkInt "fold stops at the bad sequence"
                 (2, let val seen = ref 0
                     in (foldUtf8 (fn (_, ()) => seen := !seen + 1) () "ab\128cd"
                         handle Malformed _ => ());
                        !seen
                     end)
      val () = Harness.checkInt "length of the empty string" (0, utf8Length "")
      val () = Harness.checkInt "length in codepoints, not bytes" (11, utf8Length mixed)
      val () = Harness.checkInt "length of a ZWJ sequence" (3, utf8Length zwjSeqU8)
      val () = checkMalformed "length raises on bad input"
                 ("invalid leading byte", fn () => utf8Length "\255")

      (* ---- incremental decoder ---- *)
      val () = Harness.section "Chunked UTF-8 decoder"
      (* feed the chunks, finish, and return everything decoded *)
      fun feedAll chunks =
        let
          val (d, out) =
            List.foldl (fn (c, (d, acc)) =>
                          let val (cps, d) = Decoder.feed (d, c) in (d, acc @ cps) end)
                       (Decoder.start, []) chunks
        in Decoder.finish d; out end
      val () = Harness.checkIntList "one chunk" (decodeUtf8 mixed, feedAll [mixed])
      val () = Harness.checkIntList "no chunks" ([], feedAll [])
      val () = Harness.checkIntList "empty chunks" ([0x20AC], feedAll ["", "\226", "", "\130\172", ""])
      val () = Harness.checkIntList "one byte at a time"
                 (decodeUtf8 mixed, feedAll (List.map String.str (String.explode mixed)))
      val () = Harness.checkInt "every split into two chunks"
                 (0, upto (0, String.size mixed)
                       (fn (i, bad) =>
                          if feedAll [String.substring (mixed, 0, i), String.extract (mixed, i, NONE)]
                             = decodeUtf8 mixed
                          then bad else bad + 1) 0)
      val () = Harness.checkIntList "a chunk gives only the finished codepoints"
                 ([0x61], #1 (Decoder.feed (Decoder.start, "a\240\159")))
      val () = Harness.checkIntList "and the next chunk completes the rest"
                 ([0x1F600, 0x62],
                  #1 (Decoder.feed (#2 (Decoder.feed (Decoder.start, "a\240\159")), "\152\128b")))
      val () = checkMalformed "finish inside a sequence"
                 ("truncated 4-byte sequence",
                  fn () => Decoder.finish (#2 (Decoder.feed (Decoder.start, "a\240\159"))))
      val () = checkMalformed "finish inside a 2-byte sequence"
                 ("truncated 2-byte sequence",
                  fn () => Decoder.finish (#2 (Decoder.feed (Decoder.start, "\195"))))
      val () = Harness.checkBool "finish at a boundary"
                 (true, (Decoder.finish (#2 (Decoder.feed (Decoder.start, euroU8))); true))
      val () = Harness.checkBool "finish with no input" (true, (Decoder.finish Decoder.start; true))
      val () = checkMalformed "bad byte in a chunk"
                 ("unexpected continuation byte", fn () => Decoder.feed (Decoder.start, "a\128"))
      val () = checkMalformed "bad continuation across chunks"
                 ("expected continuation byte",
                  fn () => Decoder.feed (#2 (Decoder.feed (Decoder.start, "\226\130")), "A"))
      val () = checkMalformed "surrogate across chunks"
                 ("surrogate codepoint",
                  fn () => Decoder.feed (#2 (Decoder.feed (Decoder.start, "\237")), "\160\128"))
      (* a chunk that ends inside a sequence which can no longer be valid is
         refused at once, and for what is wrong with it, not as truncated *)
      fun feedReason s = malformed (fn () => Decoder.feed (Decoder.start, s))
      val () = Harness.checkStringList "unfinishable prefixes are named for what they are"
                 (["overlong 3-byte sequence", "surrogate codepoint",
                   "overlong 4-byte sequence", "codepoint out of range",
                   "overlong 2-byte sequence", "codepoint out of range",
                   "expected continuation byte", "expected continuation byte"],
                  List.map feedReason
                    ["\224\128", "\237\160", "\240\128", "\244\144",
                     "\192", "\245", "\226\040", "\240\159\040"])
      val () = Harness.checkStringList "prefixes that can still be finished are kept"
                 (["no exception", "no exception", "no exception", "no exception"],
                  List.map feedReason ["\224\160", "\237\159", "\240\144\128", "\244\143"])

      (* ---- UTF-32 ---- *)
      val () = Harness.section "UTF-32"
      val () = Harness.checkString "encode BE" ("\000\001\246\000", encodeUtf32 BE [0x1F600])
      val () = Harness.checkString "encode LE" ("\000\246\001\000", encodeUtf32 LE [0x1F600])
      val () = Harness.checkString "encode BE, two codepoints"
                 ("\000\000\000\065\000\016\255\255", encodeUtf32 BE [0x41, 0x10FFFF])
      val () = Harness.checkIntList "decode BE" ([0x1F600], decodeUtf32 BE "\000\001\246\000")
      val () = Harness.checkIntList "decode LE" ([0x1F600], decodeUtf32 LE "\000\246\001\000")
      val () = Harness.checkIntList "decode the edges"
                 ([0, 0xD7FF, 0xE000, 0x10FFFF],
                  decodeUtf32 BE "\000\000\000\000\000\000\215\255\000\000\224\000\000\016\255\255")
      val () = Harness.checkIntList "a byte order mark is an ordinary codepoint"
                 ([0xFEFF, 0x41], decodeUtf32 LE "\255\254\000\000\065\000\000\000")
      val () = checkMalformed "length 3"
                 ("UTF-32 length is not a multiple of 4", fn () => decodeUtf32 BE "\000\000\065")
      val () = checkMalformed "length 5"
                 ("UTF-32 length is not a multiple of 4",
                  fn () => decodeUtf32 LE "\065\000\000\000\066")
      val () = checkMalformed "U+110000"
                 ("codepoint out of range", fn () => decodeUtf32 BE "\000\017\000\000")
      val () = checkMalformed "all bits set does not overflow"
                 ("codepoint out of range", fn () => decodeUtf32 BE "\255\255\255\255")
      val () = checkMalformed "top byte set, little endian"
                 ("codepoint out of range", fn () => decodeUtf32 LE "\065\000\000\128")
      val () = checkMalformed "surrogate"
                 ("surrogate codepoint", fn () => decodeUtf32 BE "\000\000\216\000")
      val () = checkMalformed "the wrong byte order is refused"
                 ("codepoint out of range", fn () => decodeUtf32 LE "\000\000\000\065")
      val () = checkMalformed "encode a surrogate"
                 ("not a Unicode scalar value", fn () => encodeUtf32 BE [0xDFFF])
      val () = checkMalformed "encode U+110000 as UTF-32"
                 ("not a Unicode scalar value", fn () => encodeUtf32 LE [0x110000])
      val () = checkMalformed "encode a negative number as UTF-32"
                 ("not a Unicode scalar value", fn () => encodeUtf32 BE [~1])

      (* ---- sniffBom ---- *)
      val () = Harness.section "Byte order marks"
      fun bom s = case sniffBom s of NONE => "none" | SOME (name, k) => name ^ " " ^ Int.toString k
      val () = Harness.checkStringList "each mark"
                 (["UTF-8 3", "UTF-16BE 2", "UTF-16LE 2", "UTF-32BE 4", "UTF-32LE 4"],
                  List.map bom ["\239\187\191abc", "\254\255\000a", "\255\254a\000",
                                "\000\000\254\255\000\000\000a", "\255\254\000\000a\000\000\000"])
      val () = Harness.checkStringList "the mark alone"
                 (["UTF-8 3", "UTF-16BE 2", "UTF-16LE 2", "UTF-32BE 4", "UTF-32LE 4"],
                  List.map bom ["\239\187\191", "\254\255", "\255\254",
                                "\000\000\254\255", "\255\254\000\000"])
      val () = Harness.checkStringList "no mark"
                 (["none", "none", "none", "none", "none", "none"],
                  List.map bom ["", "abc", "\239\187", "\254", "\000\000\254", "a\239\187\191"])
      val () = Harness.checkString "UTF-16LE mark and one NUL byte is not UTF-32"
                 ("UTF-16LE 2", bom "\255\254\000")
      val () = Harness.checkBool "what the mark encodes is U+FEFF, in each encoding"
                 (true, decodeUtf8 "\239\187\191" = [0xFEFF]
                        andalso decodeUtf16 BE "\254\255" = [0xFEFF]
                        andalso decodeUtf16 LE "\255\254" = [0xFEFF]
                        andalso decodeUtf32 BE "\000\000\254\255" = [0xFEFF]
                        andalso decodeUtf32 LE "\255\254\000\000" = [0xFEFF])

      (* ---- Hangul ---- *)
      val () = Harness.section "Hangul normalization"
      val () = Harness.checkIntList "NFD of the first syllable"
                 ([0x1100, 0x1161], normalize NFD [0xAC00])
      val () = Harness.checkIntList "NFD of a syllable with a trailing consonant"
                 ([0x1100, 0x1161, 0x11A8], normalize NFD [0xAC01])
      (* the example of the Unicode Standard, section 3.12 *)
      val () = Harness.checkIntList "NFD of U+D4DB"
                 ([0x1111, 0x1171, 0x11B6], normalize NFD [0xD4DB])
      val () = Harness.checkIntList "NFC of its jamo" ([0xD4DB], normalize NFC [0x1111, 0x1171, 0x11B6])
      val () = Harness.checkIntList "NFD of the last syllable"
                 ([0x1112, 0x1175, 0x11C2], normalize NFD [0xD7A3])
      val () = Harness.checkIntList "NFC of two jamo" ([0xAC00], normalize NFC [0x1100, 0x1161])
      val () = Harness.checkIntList "NFC of a syllable and a trailing consonant"
                 ([0xAC01], normalize NFC [0xAC00, 0x11A8])
      val () = Harness.checkIntList "NFC leaves a syllable alone" ([0xD4DB], normalize NFC [0xD4DB])
      val () = Harness.checkIntList "a full syllable takes no second trailing consonant"
                 ([0xAC01, 0x11A8], normalize NFC [0xAC01, 0x11A8])
      val () = Harness.checkIntList "U+11A7 is not a trailing consonant"
                 ([0xAC00, 0x11A7], normalize NFC [0x1100, 0x1161, 0x11A7])
      val () = Harness.checkIntList "a vowel after a vowel stays"
                 ([0xAC00, 0x1161], normalize NFC [0x1100, 0x1161, 0x1161])
      val () = Harness.checkIntList "a mark between the jamo blocks composition"
                 ([0x1100, 0x300, 0x1161], normalize NFC [0x1100, 0x300, 0x1161])
      val () = Harness.checkIntList "jamo just outside the composing ranges"
                 ([0x1113, 0x1161, 0x1100, 0x1176, 0x10FF, 0x1160],
                  normalize NFC [0x1113, 0x1161, 0x1100, 0x1176, 0x10FF, 0x1160])
      val () = Harness.checkIntList "codepoints next to the syllable block"
                 ([0xABFF, 0xD7A4], normalize NFD [0xABFF, 0xD7A4])
      val () = Harness.checkIntList "a run of syllables"
                 ([0xD55C, 0xAE00], normalize NFC (normalize NFD [0xD55C, 0xAE00]))
      (* every syllable, numbered by counting through leading consonant, vowel
         and trailing consonant, not by the division the library uses *)
      val hangulBad =
        upto (0, 18) (fn (l, bad) =>
          upto (0, 20) (fn (v, bad) =>
            upto (0, 27) (fn (t, bad) =>
              let
                val syllable = 0xAC00 + (l * 21 + v) * 28 + t
                val jamo = [0x1100 + l, 0x1161 + v] @ (if t = 0 then [] else [0x11A7 + t])
              in
                if normalize NFD [syllable] = jamo andalso normalize NFC jamo = [syllable]
                   andalso normalize NFKD [syllable] = jamo
                   andalso normalize NFKC jamo = [syllable]
                then bad else bad + 1
              end) bad) bad) 0
      val () = Harness.checkInt "all 11,172 syllables, both ways" (0, hangulBad)

      (* ---- NFKC / NFKD ---- *)
      val () = Harness.section "Compatibility normalization"
      val () = Harness.checkIntList "NFKD of the fi ligature" ([0x66, 0x69], normalize NFKD [0xFB01])
      val () = Harness.checkIntList "NFKC of the fi ligature" ([0x66, 0x69], normalize NFKC [0xFB01])
      val () = Harness.checkIntList "NFC keeps the ligature" ([0xFB01], normalize NFC [0xFB01])
      val () = Harness.checkIntList "NFD keeps the ligature" ([0xFB01], normalize NFD [0xFB01])
      val () = Harness.checkIntList "NFKD of one half" ([0x31, 0x2044, 0x32], normalize NFKD [0xBD])
      val () = Harness.checkIntList "NFKD of circled 1 and fullwidth A"
                 ([0x31, 0x41], normalize NFKD [0x2460, 0xFF21])
      val () = Harness.checkIntList "NFKC composes after the compatibility mapping"
                 ([0x1E61], normalize NFKC [0x1E9B])
      val () = Harness.checkIntList "where NFC changes nothing" ([0x1E9B], normalize NFC [0x1E9B])
      val () = Harness.checkIntList "and NFD only splits canonically"
                 ([0x17F, 0x307], normalize NFD [0x1E9B])
      val () = Harness.checkIntList "NFKD goes on to the long s" ([0x73, 0x307], normalize NFKD [0x1E9B])
      val () = Harness.checkIntList "NFKC of halfwidth katakana with a voiced mark"
                 ([0x30AC], normalize NFKC [0xFF76, 0xFF9E])
      val () = Harness.checkIntList "NFKC does canonical work too" ([0xC5], normalize NFKC [0x212B])
      val () = Harness.checkIntList "NFKD orders marks"
                 ([0x71, 0x323, 0x301], normalize NFKD [0x71, 0x301, 0x323])
      val () = Harness.checkIntList "empty input, all four forms"
                 ([], List.concat (List.map (fn f => normalize f []) [NFC, NFD, NFKC, NFKD]))
      val () = Harness.checkIntList "ASCII is untouched by all four"
                 ([0x41, 0x7A, 0x41, 0x7A, 0x41, 0x7A, 0x41, 0x7A],
                  List.concat (List.map (fn f => normalize f [0x41, 0x7A]) [NFC, NFD, NFKC, NFKD]))
      val () = Harness.checkIntList "NFKC leaves any int alone"
                 ([2147483647, 0x301, ~5, 0x301],
                  normalize NFKC [2147483647, 0x301, ~5, 0x301] handle Overflow => [])
      val () = Harness.checkIntList "NFD of the smallest int" ([valOf Int.minInt handle Option => 0],
                 normalize NFD [valOf Int.minInt handle Option => 0] handle Overflow => [])

      (* ---- against Python's unicodedata (Unicode 16.0.0) ---- *)
      val () = Harness.section "Normalization against the reference"
      fun everyCodepoint form =
        hex (upto (0, 0x10FFFF) (fn (cp, h) => hashList (normalize form [cp], h)) fnv0)
      val () = Harness.checkString "NFD of every codepoint" ("3A3387A8", everyCodepoint NFD)
      val () = Harness.checkString "NFC of every codepoint" ("EF4292ED", everyCodepoint NFC)
      val () = Harness.checkString "NFKD of every codepoint" ("C40A6901", everyCodepoint NFKD)
      val () = Harness.checkString "NFKC of every codepoint" ("EAE79E5F", everyCodepoint NFKC)
      fun everySequence form =
        hex (overSequences (normPool, 20000, 6)
               (fn (seq, h) => hashList (normalize form seq, h)) fnv0)
      val () = Harness.checkString "NFD of 20,000 sequences" ("500FBA4E", everySequence NFD)
      val () = Harness.checkString "NFC of 20,000 sequences" ("342EE851", everySequence NFC)
      val () = Harness.checkString "NFKD of 20,000 sequences" ("102B77F8", everySequence NFKD)
      val () = Harness.checkString "NFKC of 20,000 sequences" ("3FFA9AC5", everySequence NFKC)

      (* ---- NFC in linear time ---- *)
      val () = Harness.section "Long input"
      val long = List.tabulate (200000, fn i => 0x61 + i mod 26)
      val () = Harness.checkBool "NFC of 200,000 ASCII codepoints" (true, normalize NFC long = long)
      val marks = 0x61 :: List.tabulate (50000, fn _ => 0x301)
      val () = Harness.checkInt "NFC of one letter and 50,000 marks"
                 (50000, List.length (normalize NFC marks))
      val () = Harness.checkIntList "which starts with the composed letter"
                 ([0xE1, 0x301], List.take (normalize NFC marks, 2))
      (* one long run of marks of two classes, out of order: needs a sort
         that is not quadratic (an insertion sort takes minutes here) *)
      val mixed = 0x61 :: List.tabulate (200000, fn i => if i mod 2 = 0 then 0x301 else 0x323)
      val sorted = 0x61 :: List.tabulate (200000, fn i => if i < 100000 then 0x323 else 0x301)
      val () = Harness.checkBool "NFD of 200,000 marks alternating between two classes"
                 (true, normalize NFD mixed = sorted)
      val () = Harness.checkBool "NFC of the same"
                 (true, normalize NFC mixed = 0x1EA1 :: List.tl (List.tl sorted))
      (* three classes with equal ones far apart: U+0300 and U+0301 are both
         230 and must keep their order around the 220 and 202 marks *)
      val () = Harness.checkIntList "the sort is stable"
                 ([0x71, 0x327, 0x327, 0x323, 0x323, 0x301, 0x300, 0x301, 0x300],
                  normalize NFD [0x71, 0x301, 0x323, 0x300, 0x327, 0x301, 0x323, 0x300, 0x327])
      (* long runs of marks of many classes, against the reference *)
      fun markRuns form =
        hex (overSequences (markPool, 20000, 40)
               (fn (seq, h) => hashList (normalize form seq, h)) fnv0)
      val () = Harness.checkString "NFD of 20,000 runs of up to 40 marks" ("970AAC36", markRuns NFD)
      val () = Harness.checkString "NFC of 20,000 runs of up to 40 marks" ("23587778", markRuns NFC)
      val pairs = List.concat (List.tabulate (100000, fn _ => [0x65, 0x301]))
      val () = Harness.checkBool "NFC of 100,000 letter and accent pairs"
                 (true, normalize NFC pairs = List.tabulate (100000, fn _ => 0xE9))

      (* ---- isNormalized ---- *)
      val () = Harness.section "isNormalized"
      val forms = [NFC, NFD, NFKC, NFKD]
      fun flags cps = List.map (fn f => isNormalized f cps) forms
      fun checkFlags name (expected, cps) =
        Harness.checkString name
          (expected, String.concatWith " " (List.map Bool.toString (flags cps)))
      val () = checkFlags "empty" ("true true true true", [])
      val () = checkFlags "ASCII" ("true true true true", [0x48, 0x69])
      val () = checkFlags "precomposed letter" ("true false true false", [0xE9])
      val () = checkFlags "letter and accent" ("false true false true", [0x65, 0x301])
      val () = checkFlags "accent that cannot compose" ("true true true true", [0x71, 0x301])
      val () = checkFlags "marks out of order" ("false false false false", [0x71, 0x301, 0x323])
      val () = checkFlags "marks in order" ("true true true true", [0x71, 0x323, 0x301])
      val () = checkFlags "ligature" ("true true false false", [0xFB01])
      val () = checkFlags "singleton" ("false false false false", [0x212B])
      val () = checkFlags "composition exclusion" ("false false false false", [0x958])
      val () = checkFlags "Hangul syllable" ("true false true false", [0xD4DB])
      val () = checkFlags "Hangul jamo" ("false true false true", [0x1111, 0x1171, 0x11B6])
      val () = checkFlags "a lone vowel jamo" ("true true true true", [0x61, 0x1161])
      val () = checkFlags "not a codepoint" ("true true true true", [~1, 0x110000])
      fun consistent cps =
        List.all (fn f =>
                    let val n = normalize f cps
                    in isNormalized f cps = (n = cps) andalso isNormalized f n
                       andalso normalize f n = n
                    end) forms
      val () = Harness.checkInt "agrees with normalize on every codepoint"
                 (0, upto (0, 0x10FFFF)
                       (fn (cp, bad) =>
                          if List.all (fn f => isNormalized f [cp] = (normalize f [cp] = [cp])) forms
                          then bad else bad + 1) 0)
      val () = Harness.checkInt "agrees with normalize on 20,000 sequences, and is idempotent"
                 (0, overSequences (normPool, 20000, 6)
                       (fn (seq, bad) => if consistent seq then bad else bad + 1) 0)

      (* ---- normalizeString ---- *)
      val () = Harness.section "normalizeString"
      val () = Harness.checkString "NFC" (eacuteU8, normalizeString NFC ("e" ^ acuteU8))
      val () = Harness.checkString "NFD" ("e" ^ acuteU8, normalizeString NFD eacuteU8)
      val () = Harness.checkString "NFKC" ("fi", normalizeString NFKC "\239\172\129")
      val () = Harness.checkString "empty" ("", normalizeString NFKD "")
      val () = Harness.checkString "Hangul" ("\237\147\155",
                 normalizeString NFC (encodeUtf8 [0x1111, 0x1171, 0x11B6]))
      val () = checkMalformed "invalid UTF-8"
                 ("truncated 2-byte sequence", fn () => normalizeString NFC "\195")

      (* ---- case mappings ---- *)
      val () = Harness.section "Case mappings"
      val u = decodeUtf8
      val () = Harness.checkIntList "toUpper ASCII" (u "HELLO, WORLD 1", toUpper (u "Hello, World 1"))
      val () = Harness.checkIntList "toLower ASCII" (u "hello, world 1", toLower (u "Hello, World 1"))
      val () = Harness.checkIntList "empty" ([], toLower [] @ toUpper [] @ toTitle [] @ caseFoldFull [])
      val () = Harness.checkIntList "toUpper sharp s is two letters"
                 (u "STRASSE", toUpper [0x73, 0x74, 0x72, 0x61, 0xDF, 0x65])
      val () = Harness.checkIntList "toLower dotted capital I"
                 ([0x69, 0x307], toLower [0x130])
      val () = Harness.checkIntList "toUpper fi ligature" ([0x46, 0x49], toUpper [0xFB01])
      val () = Harness.checkIntList "toTitle fi ligature" ([0x46, 0x69], toTitle [0xFB01])
      val () = Harness.checkIntList "toLower Latin Extended and Cyrillic"
                 ([0x101, 0x450, 0x10428], toLower [0x100, 0x400, 0x10400])
      val () = Harness.checkIntList "toUpper Latin Extended and Cyrillic"
                 ([0x100, 0x400, 0x10400], toUpper [0x101, 0x450, 0x10428])
      val () = Harness.checkIntList "digraph: lower, title, upper"
                 ([0x1C6, 0x1C5, 0x1C4], toLower [0x1C5] @ toTitle [0x1C6] @ toUpper [0x1C6])
      val () = Harness.checkIntList "uncased codepoints stay"
                 ([0x31, 0x4E2D, 0x20, 0x1F600], toUpper (toLower [0x31, 0x4E2D, 0x20, 0x1F600]))
      val () = Harness.checkIntList "not codepoints stay"
                 ([~1, 0x110000, 0xD800], toUpper (toLower [~1, 0x110000, 0xD800]))
      (* Final_Sigma *)
      val () = Harness.checkIntList "final sigma at the end of a word"
                 ([0x3BF, 0x3B4, 0x3BF, 0x3C2], toLower [0x39F, 0x394, 0x39F, 0x3A3])
      val () = Harness.checkIntList "sigma alone is not final" ([0x3C3], toLower [0x3A3])
      val () = Harness.checkIntList "sigma inside a word"
                 ([0x3B1, 0x3C3, 0x3B1], toLower [0x391, 0x3A3, 0x391])
      val () = Harness.checkIntList "sigma before punctuation is final"
                 ([0x3B1, 0x3C2, 0x2E], toLower [0x391, 0x3A3, 0x2E])
      val () = Harness.checkIntList "an apostrophe before sigma is skipped"
                 ([0x3B1, 0x27, 0x3C2], toLower [0x391, 0x27, 0x3A3])
      val () = Harness.checkIntList "an apostrophe after sigma is skipped"
                 ([0x3B1, 0x3C3, 0x27, 0x3B1], toLower [0x391, 0x3A3, 0x27, 0x391])
      val () = Harness.checkIntList "sigma at the start of a word"
                 ([0x20, 0x3C3, 0x3B1], toLower [0x20, 0x3A3, 0x391])
      val () = Harness.checkIntList "two sigmas: only the last is final"
                 ([0x3B1, 0x3C3, 0x3C2], toLower [0x391, 0x3A3, 0x3A3])
      val () = Harness.checkIntList "a small final sigma is kept as it is"
                 ([0x3C2, 0x3B1], toLower [0x3C2, 0x391])
      (* toTitle *)
      val () = Harness.checkIntList "toTitle words" (u "Hello World", toTitle (u "hELLO wORLD"))
      val () = Harness.checkIntList "toTitle keeps the s of it's low" (u "It's", toTitle (u "IT'S"))
      val () = Harness.checkIntList "toTitle after a digit" (u "1St", toTitle (u "1st"))
      val () = Harness.checkIntList "toTitle with a final sigma"
                 ([0x39F, 0x3B4, 0x3BF, 0x3C2], toTitle [0x3BF, 0x3B4, 0x3BF, 0x3A3])
      (* caseFoldFull *)
      val () = Harness.checkIntList "full fold of sharp s" ([0x73, 0x73], caseFoldFull [0xDF])
      val () = Harness.checkIntList "full fold of capital sharp s" ([0x73, 0x73], caseFoldFull [0x1E9E])
      val () = Harness.checkIntList "full fold of dotted capital I" ([0x69, 0x307], caseFoldFull [0x130])
      val () = Harness.checkIntList "full fold of both sigmas" ([0x3C3, 0x3C3, 0x3C3],
                 caseFoldFull [0x3A3, 0x3C3, 0x3C2])
      val () = Harness.checkIntList "Cherokee folds to the capitals"
                 ([0x13A0, 0x13A0], caseFoldFull [0x13A0, 0xAB70])
      val () = Harness.checkIntList "while toLower goes the other way" ([0xAB70], toLower [0x13A0])
      val () = Harness.checkIntList "full fold beyond the simple fold's ranges"
                 ([0x101, 0x450], caseFoldFull [0x100, 0x400])
      val () = Harness.checkIntList "full fold agrees with the simple fold where that is defined"
                 (caseFold (u "STRASSE \195\128\195\158"), caseFoldFull (u "STRASSE \195\128\195\158"))
      (* caseFoldString *)
      val () = Harness.checkString "caseFoldString" ("strasse \195\160", caseFoldString "STRASSE \195\128")
      val () = Harness.checkString "caseFoldString of nothing" ("", caseFoldString "")
      val () = checkMalformed "caseFoldString of invalid UTF-8"
                 ("invalid leading byte", fn () => caseFoldString "\255")

      val () = Harness.section "Case mappings against the reference"
      fun everyScalar f =
        hex (upto (0, 0x10FFFF)
               (fn (cp, h) => if isSurrogate cp then h else hashList (f [cp], h)) fnv0)
      val () = Harness.checkString "toLower of every codepoint" ("8B5D5BDD", everyScalar toLower)
      val () = Harness.checkString "toUpper of every codepoint" ("F10047B5", everyScalar toUpper)
      val () = Harness.checkString "toTitle of every codepoint" ("3086F865", everyScalar toTitle)
      val () = Harness.checkString "caseFoldFull of every codepoint" ("3F90004C", everyScalar caseFoldFull)
      fun caseSequences f =
        hex (overSequences (casePool, 20000, 8) (fn (seq, h) => hashList (f seq, h)) fnv0)
      val () = Harness.checkString "toLower of 20,000 sequences" ("9F6E1854", caseSequences toLower)
      val () = Harness.checkString "toUpper of 20,000 sequences" ("B5331AE5", caseSequences toUpper)
      val () = Harness.checkString "caseFoldFull of 20,000 sequences"
                 ("C757DB93", caseSequences caseFoldFull)
      val () = Harness.checkInt "folding twice changes nothing, every codepoint"
                 (0, upto (0, 0x10FFFF)
                       (fn (cp, bad) =>
                          let val once = caseFoldFull [cp]
                          in if caseFoldFull once = once then bad else bad + 1 end) 0)

      (* ---- equalsCaseless ---- *)
      val () = Harness.section "equalsCaseless"
      fun eq (a, b) = equalsCaseless (u a, u b)
      val () = Harness.checkBool "same string" (true, eq ("abc", "abc"))
      val () = Harness.checkBool "empty strings" (true, equalsCaseless ([], []))
      val () = Harness.checkBool "empty against not" (false, equalsCaseless ([], [0x61]))
      val () = Harness.checkBool "ASCII case" (true, eq ("Hello", "hELLO"))
      val () = Harness.checkBool "different letters" (false, eq ("Hello", "Hallo"))
      val () = Harness.checkBool "a prefix is not equal" (false, eq ("Hello", "Hell"))
      val () = Harness.checkBool "sharp s against SS" (true, eq ("Stra\195\159e", "STRASSE"))
      val () = Harness.checkBool "both sigmas" (true, equalsCaseless ([0x3A3], [0x3C2]))
      val () = Harness.checkBool "precomposed against letter and accent"
                 (true, equalsCaseless ([0xC9], [0x65, 0x301]))
      val () = Harness.checkBool "angstrom sign against a with ring"
                 (true, equalsCaseless ([0x212B], [0x61, 0x30A]))
      val () = Harness.checkBool "marks in a different order"
                 (true, equalsCaseless ([0x51, 0x301, 0x323], [0x71, 0x323, 0x301]))
      val () = Harness.checkBool "an accent is not ignored"
                 (false, equalsCaseless ([0xE9], [0x65]))
      val () = Harness.checkBool "compatibility characters are not folded together"
                 (false, equalsCaseless ([0xFF21], [0x61]))
      val () = Harness.checkBool "Hangul syllable against its jamo"
                 (true, equalsCaseless ([0xD4DB], [0x1111, 0x1171, 0x11B6]))
      val () = Harness.checkBool "symmetric" (true, eq ("STRASSE", "stra\195\159e"))

      (* ---- boundaries by byte offset ---- *)
      val () = Harness.section "Grapheme boundaries"
      val () = Harness.checkIntList "empty string" ([0], graphemeBoundaries "")
      val () = Harness.checkIntList "ASCII" ([0, 1, 2, 3], graphemeBoundaries "abc")
      val () = Harness.checkIntList "base and mark" ([0, 3, 4, 5], graphemeBoundaries ("a" ^ acuteU8 ^ "bc"))
      val () = Harness.checkIntList "one cluster" ([0, 11], graphemeBoundaries zwjSeqU8)
      val () = Harness.checkIntList "two flags" ([0, 8, 16], graphemeBoundaries (flagU8 ^ flagU8))
      val () = Harness.checkIntList "CR LF, then LF" ([0, 2, 3], graphemeBoundaries "\013\010\010")
      val () = checkMalformed "invalid UTF-8"
                 ("unexpected continuation byte", fn () => graphemeBoundaries "ab\128")
      val () = Harness.checkInt "count: empty" (0, graphemeCount "")
      val () = Harness.checkInt "count: ASCII" (3, graphemeCount "abc")
      val () = Harness.checkInt "count: mixed" (4, graphemeCount ("a" ^ acuteU8 ^ "b" ^ euroU8 ^ flagU8))
      val () = Harness.checkInt "count: one emoji sequence" (1, graphemeCount zwjSeqU8)
      val () = checkMalformed "count: invalid UTF-8"
                 ("truncated 3-byte sequence", fn () => graphemeCount "a\226\130")
      val sample = "a" ^ acuteU8 ^ "b" ^ flagU8 ^ zwjSeqU8
      val () = Harness.checkIntList "nextBoundary from each boundary"
                 ([3, 4, 12, 23, 23],
                  List.map (fn i => nextBoundary (sample, i)) [0, 3, 4, 12, 23])
      val () = Harness.checkInt "nextBoundary of the empty string" (0, nextBoundary ("", 0))
      val () = Harness.checkInt "nextBoundary takes its offset as a boundary"
                 (* from the second regional indicator of a flag *)
                 (8, nextBoundary (flagU8, 4))
      val () = Harness.checkBool "nextBoundary: negative offset"
                 (true, (ignore (nextBoundary ("abc", ~1)); false) handle Subscript => true)
      val () = Harness.checkBool "nextBoundary: offset past the end"
                 (true, (ignore (nextBoundary ("abc", 4)); false) handle Subscript => true)
      val () = checkMalformed "nextBoundary: offset inside a codepoint"
                 ("unexpected continuation byte", fn () => nextBoundary (euroU8, 1))
      val () = Harness.checkInt "nextBoundary does not read the rest of the string"
                 (1, nextBoundary ("ab\255\255", 0))
      val () = checkMalformed "nextBoundary reads one codepoint past the cluster"
                 ("invalid leading byte", fn () => nextBoundary ("a\255", 0))
      (* the three views agree with `graphemes` *)
      fun slices (s, a :: (rest as b :: _)) = String.substring (s, a, b - a) :: slices (s, rest)
        | slices _ = []
      fun walk (s, i) = if i >= String.size s then [i] else i :: walk (s, nextBoundary (s, i))
      fun viewsAgree s =
        let val gs = graphemes s and bs = graphemeBoundaries s
        in slices (s, bs) = gs andalso graphemeCount s = List.length gs
           andalso walk (s, 0) = bs
        end
      val () = Harness.checkBool "agree with graphemes on the earlier examples"
                 (true, List.all viewsAgree
                          ["", "abc", flagU8, zwjSeqU8, grinU8, "\013\010",
                           "a" ^ acuteU8 ^ "b" ^ euroU8 ^ flagU8,
                           encodeUtf8 [0x915, 0x93C, 0x94D, 0x200D, 0x937],
                           encodeUtf8 [0x1F468, 0x1F3FB, 0x200D, 0x1F469, 0x1F3FB, 0x1F469],
                           encodeUtf8 [0x1100, 0x1161, 0x11A8, 0xAC00, 0x11A8, 0xAC01, 0x1100],
                           encodeUtf8 [0x1F1FA, 0x1F1F8, 0x1F1FA], encodeUtf8 [0x61, 0x600, 0x661]])
      val () = Harness.checkInt "agree with graphemes on 20,000 sequences"
                 (0, overSequences (clusterPool, 20000, 10)
                       (fn (seq, bad) => if viewsAgree (encodeUtf8 seq) then bad else bad + 1) 0)

      (* ---- widthWith ---- *)
      val () = Harness.section "Ambiguous width"
      val wide = widthWith {ambiguousWide = true}
      val narrow = widthWith {ambiguousWide = false}
      val () = Harness.checkIntList "ambiguous codepoints, wide"
                 ([2, 2, 2, 2], List.map wide [0xA1, 0x391, 0x410, 0x2500])
      val () = Harness.checkIntList "ambiguous codepoints, narrow"
                 ([1, 1, 1, 1], List.map narrow [0xA1, 0x391, 0x410, 0x2500])
      val () = Harness.checkIntList "others do not change"
                 ([1, 2, 0, 0, 1, 1], List.map wide [0x41, 0x4E2D, 0x200B, 0x5BF, ~1, 0x110000])
      val () = Harness.checkIntList "an ambiguous mark stays 0" ([0, 0], [wide 0x300, narrow 0x300])
      val () = Harness.checkIntList "private use is ambiguous" ([2, 1], [wide 0xE000, narrow 0xE000])
      val (same, widened, other) =
        upto (0, 0x10FFFF)
          (fn (cp, (same, widened, other)) =>
             if narrow cp <> width cp then (same, widened, other + 1)
             else if wide cp = width cp then (same + 1, widened, other)
             else if wide cp = 2 andalso width cp = 1 then (same, widened + 1, other)
             else (same, widened, other + 1))
          (0, 0, 0)
      (* 138,371: the reference script's count of East_Asian_Width A codepoints
         that `width` gives 1 *)
      val () = Harness.checkIntList "every codepoint: same, widened, anything else"
                 ([975741, 138371, 0], [same, widened, other])

      (* ---- stringWidth ---- *)
      val () = Harness.section "stringWidth"
      fun sw cps = stringWidth (encodeUtf8 cps)
      val () = Harness.checkInt "empty" (0, stringWidth "")
      val () = Harness.checkInt "ASCII" (5, stringWidth "Hello")
      val () = Harness.checkInt "letter and accent" (1, stringWidth ("e" ^ acuteU8))
      val () = Harness.checkInt "CJK" (4, sw [0x4E2D, 0x6587])
      val () = Harness.checkInt "emoji" (2, stringWidth grinU8)
      val () = Harness.checkInt "emoji ZWJ sequence" (2, stringWidth zwjSeqU8)
      val () = Harness.checkInt "family of four" (2, sw [0x1F468, 0x200D, 0x1F469, 0x200D, 0x1F467, 0x200D, 0x1F466])
      val () = Harness.checkInt "flag" (2, stringWidth flagU8)
      val () = Harness.checkInt "two flags" (4, stringWidth (flagU8 ^ flagU8))
      val () = Harness.checkInt "a lone regional indicator" (2, sw [0x1F1FA])
      val () = Harness.checkInt "three regional indicators" (4, sw [0x1F1FA, 0x1F1F8, 0x1F1FA])
      val () = Harness.checkInt "narrow pictograph" (1, sw [0x2764])
      val () = Harness.checkInt "narrow pictograph with U+FE0F" (2, sw [0x2764, 0xFE0F])
      val () = Harness.checkInt "wide pictograph with U+FE0E" (1, sw [0x231A, 0xFE0E])
      val () = Harness.checkInt "wide pictograph alone" (2, sw [0x231A])
      val () = Harness.checkInt "skin tone" (2, sw [0x1F44D, 0x1F3FD])
      val () = Harness.checkInt "keycap" (2, sw [0x31, 0xFE0F, 0x20E3])
      val () = Harness.checkInt "digit and U+20E3 without U+FE0F" (1, sw [0x31, 0x20E3])
      val () = Harness.checkInt "a letter with U+FE0F is not an emoji" (1, sw [0x61, 0xFE0F])
      val () = Harness.checkInt "Hangul jamo cluster" (2, sw [0x1100, 0x1161, 0x11A8])
      val () = Harness.checkInt "Hangul syllable" (2, sw [0xD4DB])
      val () = Harness.checkInt "Devanagari conjunct is the sum" (2, sw [0x915, 0x94D, 0x937])
      val () = Harness.checkInt "zero-width space" (0, sw [0x200B])
      val () = Harness.checkInt "control characters count 1 each" (4, stringWidth "a\013\010b")
      val () = Harness.checkInt "the demo's sample" (12,
                 stringWidth ("Cafe" ^ acuteU8 ^ " " ^ euroU8 ^ " \228\184\173 " ^ zwjSeqU8))
      val () = checkMalformed "invalid UTF-8"
                 ("unexpected continuation byte", fn () => stringWidth "a\128")
      val () = Harness.checkInt "equals the sum of width where there is no emoji"
                 (0, overSequences (normPool, 5000, 6)
                       (fn (seq, bad) =>
                          if sw seq = List.foldl (fn (cp, k) => k + width cp) 0 seq
                          then bad else bad + 1) 0)
    in
      ()
    end

  fun run () = (Harness.reset (); runAll (); runMore (); Harness.run ())
end

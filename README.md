# sml-unicode

[![CI](https://github.com/sjqtentacles/sml-unicode/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-unicode/actions/workflows/ci.yml)

Pure Standard ML Unicode utilities: UTF-8 / UTF-16 / UTF-32 codecs (strict,
lossy and chunked), normalization (NFC / NFD / NFKC / NFKD), case mapping and
folding, extended grapheme-cluster segmentation (UAX #29), and East-Asian
display width. No FFI, no threads, no
clock — every function is a deterministic transform of its input and tables
from the Unicode Character Database, version 16.0.0, vendored as SML source. Builds with both **MLton** and **Poly/ML**.

Codepoints are plain `int`s (Unicode scalar values); byte strings are ordinary
SML `string`s. The codecs map between the two.

## API

The public API (`signature UNICODE`):

```sml
exception Malformed of string

(* UTF-8 *)
val decodeUtf8  : string -> int list
val encodeUtf8  : int list -> string
datatype 'a result = Ok of 'a | Err of {offset : int, reason : string}
val decodeUtf8Result : string -> int list result
val validateUtf8     : string -> int option        (* offset of the first error *)
val decodeUtf8Lossy  : string -> int list          (* U+FFFD for each bad part  *)
val foldUtf8    : (int * 'a -> 'a) -> 'a -> string -> 'a
val utf8Length  : string -> int

(* UTF-8 arriving in chunks *)
structure Decoder :
sig
  type decoder
  val start  : decoder
  val feed   : decoder * string -> int list * decoder
  val finish : decoder -> unit
end

(* UTF-16, UTF-32 *)
datatype endian = BE | LE
val decodeUtf16 : endian -> string -> int list
val encodeUtf16 : endian -> int list -> string
val decodeUtf32 : endian -> string -> int list
val encodeUtf32 : endian -> int list -> string
val sniffBom    : string -> (string * int) option  (* encoding name, mark length *)

(* normalization *)
datatype form = NFC | NFD | NFKC | NFKD
val normalize       : form -> int list -> int list
val normalizeString : form -> string -> string
val isNormalized    : form -> int list -> bool

(* case *)
val caseFold       : int list -> int list          (* simple, common-case *)
val caseFoldString : string -> string
val caseFoldFull   : int list -> int list
val toLower        : int list -> int list
val toUpper        : int list -> int list
val toTitle        : int list -> int list
val equalsCaseless : int list * int list -> bool

(* segmentation: extended grapheme clusters *)
val graphemes          : string -> string list     (* UTF-8 substrings *)
val graphemeBoundaries : string -> int list        (* byte offsets     *)
val nextBoundary       : string * int -> int
val graphemeCount      : string -> int

(* monospace display width: 0 combining/zero-width, 2 wide/fullwidth, else 1 *)
val width       : int -> int
val widthWith   : {ambiguousWide : bool} -> int -> int
val stringWidth : string -> int                    (* per cluster *)
```

## Usage

```sml
(* UTF-8 round-trips through codepoint lists. *)
val cps = Unicode.decodeUtf8 "Caf\195\169"      (* => [0x43,0x61,0x66,0xE9] *)
val s   = Unicode.encodeUtf8 cps                (* => "Caf\195\169"          *)

(* UTF-16 with explicit byte order; supplementary planes use surrogate pairs. *)
val u16 = Unicode.encodeUtf16 Unicode.BE [0x1F600]   (* "\216\061\222\000" *)

(* NFC collapses base + combining mark into a precomposed codepoint. *)
val nfc = Unicode.normalize Unicode.NFC [0x0065, 0x0301]   (* => [0x00E9]   *)
val nfd = Unicode.normalize Unicode.NFD [0x00E9]           (* => [0x0065,0x0301] *)

(* Simple case folding for case-insensitive comparison. *)
val folded = Unicode.caseFold (Unicode.decodeUtf8 "STRASSE")  (* "strasse" *)

(* Extended grapheme clusters keep combining marks, flags, and ZWJ emoji
   sequences together. *)
val gs = Unicode.graphemes "a\204\129bc"   (* => ["a\204\129", "b", "c"]    *)

(* Display width. *)
val w  = Unicode.width 0x4E2D              (* CJK ideograph => 2            *)
```

Decoding input that may be damaged, or that arrives in pieces:

```sml
val bad  = Unicode.validateUtf8 "ab\128c"              (* => SOME 2 *)
val res  = Unicode.decodeUtf8Result "ab\128c"
             (* => Err {offset = 2, reason = "unexpected continuation byte"} *)
val cps  = Unicode.decodeUtf8Lossy "ab\128c"           (* => [0x61,0x62,0xFFFD,0x63] *)
val n    = Unicode.utf8Length "Caf\195\169"            (* => 4 codepoints *)

(* A euro sign split across two chunks. *)
val (out1, d) = Unicode.Decoder.feed (Unicode.Decoder.start, "a\226\130")  (* [0x61]   *)
val (out2, d) = Unicode.Decoder.feed (d, "\172")                          (* [0x20AC] *)
val ()        = Unicode.Decoder.finish d      (* raises Malformed if a sequence is unfinished *)

val enc = Unicode.sniffBom "\239\187\191hello"         (* => SOME ("UTF-8", 3) *)
```

Normalization forms, case, and whole strings:

```sml
val fi  = Unicode.normalize Unicode.NFKC [0xFB01]        (* fi ligature => [0x66,0x69] *)
val han = Unicode.normalize Unicode.NFD [0xD55C]         (* => [0x1112,0x1161,0x11AB]  *)
val ok  = Unicode.isNormalized Unicode.NFC [0x65, 0x301] (* => false *)
val s   = Unicode.normalizeString Unicode.NFC "e\204\129" (* => "\195\169" *)

val up  = Unicode.toUpper (Unicode.decodeUtf8 "stra\195\159e")   (* "STRASSE" *)
val lo  = Unicode.toLower [0x39F, 0x394, 0x39F, 0x3A3]  (* final sigma: [0x3BF,0x3B4,0x3BF,0x3C2] *)
val ti  = Unicode.toTitle (Unicode.decodeUtf8 "it's here")       (* "It's Here" *)
val eq  = Unicode.equalsCaseless (Unicode.decodeUtf8 "Stra\195\159e",
                                  Unicode.decodeUtf8 "STRASSE")   (* => true *)

(* Byte offsets for an editor's cursor, and columns for a terminal. *)
val bs  = Unicode.graphemeBoundaries "a\204\129bc"       (* => [0, 3, 4, 5] *)
val nx  = Unicode.nextBoundary ("a\204\129bc", 0)        (* => 3 *)
val cols = Unicode.stringWidth "\240\159\145\168\226\128\141\240\159\145\169"
                                                        (* one ZWJ emoji => 2 *)
val wide = Unicode.widthWith {ambiguousWide = true} 0x391   (* Greek Alpha => 2 *)
```

Run [`examples/demo.sml`](examples/demo.sml) with `make example` for a full
tour (codepoints, normalization, case mappings, a lossy decode, and per-cluster
width info).

## Behaviour notes

- **UTF-8 decoding** rejects lone continuation bytes, truncated multi-byte
  sequences, overlong encodings, and surrogate-range codepoints by raising
  `Malformed`. Encoding rejects non-scalar values (out of range or surrogate).
  `decodeUtf8Result` and `validateUtf8` report the byte offset where the first
  ill-formed sequence starts instead of raising. `decodeUtf8Lossy` never fails:
  it puts one U+FFFD in place of each maximal ill-formed subpart, as the
  Unicode Standard (section 3.9) recommends and as browsers and Python do.
- **`Decoder`** decodes input that arrives in chunks: `feed` returns the
  codepoints finished so far and keeps an unfinished sequence (at most three
  bytes) for the next chunk; `finish` raises `Malformed` if the input ended
  inside one. On bad input the message can differ from `decodeUtf8`'s.
- **UTF-16** combines surrogate pairs on decode and emits them on encode;
  odd-length input and unpaired surrogates raise `Malformed`.
- **UTF-32** is four bytes per codepoint; a length that is not a multiple of 4,
  a surrogate, or a unit above U+10FFFF raises `Malformed`.
- **Byte order marks** are not stripped or written by any codec: a decoded mark
  is the codepoint U+FEFF. `sniffBom` names the encoding a leading mark
  announces and gives its length, so the caller can drop it.
- **Normalization** does decomposition with canonical ordering (NFD, NFKD) and
  canonical composition (NFC, NFKC); the K forms also apply the compatibility
  mappings. Hangul syllables and jamo are converted by arithmetic.
  `isNormalized` answers from the quick check of UAX #15 where that can decide
  and otherwise compares with `normalize`.
- **caseFold** is *simple* (1:1) common-case folding over the ranges in the
  table below; full folds that change length (e.g. `ß` → `ss`) are not
  performed. **caseFoldFull** is the complete full case folding of
  `CaseFolding.txt`.
- **toLower / toUpper / toTitle** are the full mappings, which can change the
  length (`ß` → `SS`). They take no language, so the Turkish, Azeri and
  Lithuanian rules are not applied. `toLower` applies Final_Sigma. `toTitle`
  title-cases a letter that has no cased letter before it (skipping
  case-ignorable characters such as the apostrophe) and lower-cases the rest;
  it does not find words by UAX #29, so `"1st"` becomes `"1St"`.
- **equalsCaseless** is canonical caseless matching (Unicode Standard, section
  3.13): NFD, full case fold, NFD on both sides.
- **graphemes** implements the UAX #29 extended grapheme cluster rules: CR×LF,
  control breaks, Hangul L/V/T sequences, Extend/ZWJ (GB9), SpacingMark (GB9a),
  Prepend (GB9b), Indic conjuncts (GB9c), emoji ZWJ sequences (GB11), and
  regional-indicator pairs (GB12/13). It raises `Malformed` on invalid UTF-8.
  `graphemeBoundaries`, `nextBoundary` and `graphemeCount` give the same
  segmentation as byte offsets, without copying the clusters.
- **width** gives 0 to marks and format characters, 1 to control characters. It
  looks at one codepoint at a time, so summing it over an emoji ZWJ sequence
  gives more than the 2 columns a terminal may use. **stringWidth** works per
  cluster instead: a flag, a ZWJ sequence, a pictograph with U+FE0F or a skin
  tone, and a keycap count 2; a pictograph followed by U+FE0E counts 1; any
  other cluster is the sum of its codepoints' widths. **widthWith** lets the
  caller choose 2 for East_Asian_Width Ambiguous codepoints.
- **Numbers that are not codepoints** are refused only by the codecs.
  `normalize`, the case functions and `width` accept any `int` and return it
  unchanged (width 1).

## Scope of Unicode data shipped

The tables live in [`lib/.../sml-unicode/data.sml`](lib/github.com/sjqtentacles/sml-unicode/data.sml)
as compact text that is parsed at load time. The NFC composition table is
computed then too, as the inverse of the canonical decompositions, so the two
cannot drift. The tables for the compatibility forms, the case mappings and
`widthWith` are in the second structure of the same file, `UnicodeDataExtra`,
and are parsed only when first used. That half is written by
[`tools/gen-data-extra.py`](tools/gen-data-extra.py) from the Unicode 16.0.0
database inside Python 3.14's `unicodedata` module. It is not a file of its
own because some dependents list this library's source files one by one: the
library is still the same three files, `data.sml`, `unicode.sig`, `unicode.sml`.

| Concern                     | Coverage shipped |
| --------------------------- | ---------------- |
| Canonical decomposition     | All 2,081 mappings in `UnicodeData.txt`, and the Hangul syllables by formula. |
| Compatibility decomposition | All 3,832 tagged mappings in `UnicodeData.txt`. |
| Canonical combining class   | All 934 codepoints with a non-zero class. |
| NFC composition             | Derived from the canonical decompositions above, less the composition exclusions; Hangul by formula. |
| Simple case fold (`caseFold`) | ASCII A–Z, Latin-1 (U+00C0–U+00DE), Greek (U+0391–U+03AB + final sigma), Cyrillic (U+0400–U+042F). |
| Full case fold (`caseFoldFull`) | Complete: `CaseFolding.txt` statuses C and F. |
| Lower, upper, title case    | Complete: `UnicodeData.txt` and the unconditional mappings of `SpecialCasing.txt`, with Cased and Case_Ignorable for Final_Sigma. The language-specific rules are not included. |
| East-Asian / display width  | East_Asian_Width W and F (CJK, Kana, Hangul, fullwidth forms, most emoji) → 2; General_Category Mn, Me and Cf (except U+00AD) and conjoining Hangul vowels and trailing consonants → 0; everything else → 1. East_Asian_Width A for `widthWith`. |
| Grapheme break property     | Complete Grapheme_Cluster_Break, Extended_Pictographic, and the consonants and linkers of Indic_Conjunct_Break. |

The simple fold `caseFold` is the one operation still limited to the ranges
above; other codepoints are returned unchanged. Use `caseFoldFull` or
`equalsCaseless` for text outside them.

## Installation

```
smlpkg add github.com/sjqtentacles/sml-unicode
smlpkg sync
```

The library is dependency-free and builds standalone.

## Testing

```
make test       # MLton
make test-poly  # Poly/ML
make all-tests  # both
```

Both compilers run the same suite (`test/test.sml`, 406 checks, about ten
seconds) and must print byte-identical output:

- the codecs on every one of the 1,112,064 scalar values, the first and last
  value of each encoded length, and every way a decoder can refuse its input;
- the lossy decoder on the examples of the Unicode Standard (section 3.9);
- normalization, case mapping and lossy decoding against an independent
  implementation: the tests hash the results for every codepoint and for
  pseudo-random sequences, and compare with the hashes that
  [`tools/reference-checksums.py`](tools/reference-checksums.py) computes with
  Python's `unicodedata` and `str` methods (Unicode 16.0.0);
- NFC and NFD of 200,000 marks of two alternating classes, which needs
  canonical ordering to sort in n log n steps;
- all 11,172 Hangul syllables, `isNormalized` against `normalize`, and the
  byte-offset segmentation against `graphemes`;
- grapheme segmentation (combining marks, CRLF, regional-indicator flags, ZWJ
  emoji, Indic conjuncts) and display width by property.

## Changes that an update can show

Everything that existed keeps its type, and returns what it returned, with one
exception:

- **`normalize` now converts Hangul.** `normalize NFD` turns a precomposed
  Korean syllable into its jamo (U+AC00 → U+1100 U+1161) and `normalize NFC`
  turns jamo into the syllable; before, both left Korean text as it was, which
  was not what NFD and NFC mean. Code that only calls `normalize` gets the
  correct answer after the update, but anything derived from the old output
  for Korean text changes with it. In this collection that is
  [`sml-collate`](https://github.com/sjqtentacles/sml-collate), which sorts
  by `normalize NFD`: with the new library its sort keys for Korean text are
  different (stored keys must be rebuilt), a syllable and its jamo sequence
  compare equal, Korean sorts before kana and Han instead of after, and
  `stripDiacritics` returns jamo for Korean input.

Also new, and harmless unless a caller matches on them: `datatype form` has
the constructors `NFKC` and `NFKD` as well, so an exhaustive `case` over `NFC`
and `NFD` now draws a non-exhaustive-match warning.

## License

MIT for the code. The tables in `data.sml` are derived from the Unicode
Character Database, © Unicode, Inc., and are used under the Unicode License
v3; its copyright and permission notice is in
[`LICENSE-UNICODE`](LICENSE-UNICODE) and in `data.sml` itself, so that it
travels with copies of the library.

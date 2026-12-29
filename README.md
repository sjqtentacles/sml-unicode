# sml-unicode

[![CI](https://github.com/sjqtentacles/sml-unicode/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-unicode/actions/workflows/ci.yml)

Pure Standard ML Unicode utilities: UTF-8 / UTF-16 codecs, canonical
normalization (NFC / NFD), simple case folding, extended grapheme-cluster
segmentation (UAX #29), and East-Asian display width. No FFI, no threads, no
clock — every function is a deterministic transform of its input and tables
from the Unicode Character Database, version 16.0.0, vendored as SML source. Builds with both **MLton** and **Poly/ML**.

Codepoints are plain `int`s (Unicode scalar values); byte strings are ordinary
SML `string`s. The codecs map between the two.

## API

The public API (`signature UNICODE`):

```sml
exception Malformed of string

(* codecs *)
val decodeUtf8  : string -> int list
val encodeUtf8  : int list -> string
datatype endian = BE | LE
val decodeUtf16 : endian -> string -> int list
val encodeUtf16 : endian -> int list -> string

(* normalization *)
datatype form = NFC | NFD
val normalize   : form -> int list -> int list

(* case folding (simple, common-case) *)
val caseFold    : int list -> int list

(* segmentation: extended grapheme clusters as UTF-8 substrings *)
val graphemes   : string -> string list

(* monospace display width: 0 combining/zero-width, 2 wide/fullwidth, else 1 *)
val width       : int -> int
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

Run [`examples/demo.sml`](examples/demo.sml) with `make example` for a full
tour (codepoints, an NFC/NFD example, and per-cluster width info).

## Behaviour notes

- **UTF-8 decoding** rejects lone continuation bytes, truncated multi-byte
  sequences, overlong encodings, and surrogate-range codepoints by raising
  `Malformed`. Encoding rejects non-scalar values (out of range or surrogate).
- **UTF-16** combines surrogate pairs on decode and emits them on encode;
  odd-length input and unpaired surrogates raise `Malformed`.
- **Normalization** does canonical decomposition with canonical ordering
  (NFD) and canonical composition (NFC). Hangul is left as it is: syllables are
  not decomposed and jamo are not composed. Compatibility forms (NFKC / NFKD) are
  out of scope.
- **caseFold** is *simple* (1:1) common-case folding; full folds that change
  length (e.g. `ß` → `ss`) are not performed.
- **graphemes** implements the UAX #29 extended grapheme cluster rules: CR×LF,
  control breaks, Hangul L/V/T sequences, Extend/ZWJ (GB9), SpacingMark (GB9a),
  Prepend (GB9b), Indic conjuncts (GB9c), emoji ZWJ sequences (GB11), and
  regional-indicator pairs (GB12/13). It raises `Malformed` on invalid UTF-8.
- **width** gives 0 to marks and format characters, 1 to control characters. It
  looks at one codepoint at a time, so summing it over an emoji ZWJ sequence
  gives more than the 2 columns a terminal may use.

## Scope of Unicode data shipped

The tables live in [`lib/.../sml-unicode/data.sml`](lib/github.com/sjqtentacles/sml-unicode/data.sml)
as compact text that is parsed at load time. The NFC composition table is
computed then too, as the inverse of the canonical decompositions, so the two
cannot drift.

| Concern                     | Coverage shipped |
| --------------------------- | ---------------- |
| Canonical decomposition     | All 2,081 mappings in `UnicodeData.txt`. Hangul syllables, which decompose by formula, are not covered. |
| Canonical combining class   | All 934 codepoints with a non-zero class. |
| NFC composition             | Derived from the canonical decompositions above, less the composition exclusions. |
| Simple case fold            | ASCII A–Z, Latin-1 (U+00C0–U+00DE), Greek (U+0391–U+03AB + final sigma), Cyrillic (U+0400–U+042F). |
| East-Asian / display width  | East_Asian_Width W and F (CJK, Kana, Hangul, fullwidth forms, most emoji) → 2; General_Category Mn, Me and Cf (except U+00AD) and conjoining Hangul vowels and trailing consonants → 0; everything else → 1. |
| Grapheme break property     | Complete Grapheme_Cluster_Break, Extended_Pictographic, and the consonants and linkers of Indic_Conjunct_Break. |

Case folding is the one operation still limited to the ranges above; other
codepoints are returned unchanged.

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

Both compilers run the same strict-TDD suite (`test/test.sml`): UTF-8 round
trips for ASCII / 2- / 3- / 4-byte sequences and rejection of malformed input,
UTF-16 BE/LE round trips including a surrogate pair, canonical NFC/NFD cases
with combining-mark reordering and idempotence, simple case folding, grapheme
segmentation (combining marks, CRLF, regional-indicator flags, ZWJ emoji), and
display width.

## License

MIT

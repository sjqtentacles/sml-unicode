#!/usr/bin/env python3
"""Print the reference checksums that test/test.sml compares against.

Usage:  python3 -I tools/reference-checksums.py

The tests hash what `Unicode` returns over every codepoint and over
pseudo-random sequences; this script hashes what Python returns for the same
inputs. Python must carry the same Unicode version as the tables (16.0.0,
Python 3.14). The generators here and in test/test.sml must stay in step.
"""
import sys
import unicodedata as ud

if ud.unidata_version != "16.0.0":
    sys.exit("need Unicode 16.0.0, this Python has " + ud.unidata_version)

M = 0xFFFFFFFF
FNV0 = 0x811C9DC5


def mix(x, h):
    return ((h ^ x) * 0x01000193) & M


def hash_list(xs, h):
    for x in xs:
        h = mix(x, h)
    return mix(0x110000, h)


def cps(s):
    return [ord(c) for c in s]


def rnd(x):
    return (x * 1664525 + 1013904223) & M


def pick(x):
    return x >> 16


def random_seq(pool, x, longest):
    x = rnd(x)
    n = 1 + pick(x) % longest
    out = []
    for _ in range(n):
        x = rnd(x)
        lo, hi = pool[pick(x) % len(pool)]
        x = rnd(x)
        out.append(lo + pick(x) % (hi - lo + 1))
    return out, x


def sequences(pool, count, longest=6):
    x = 1
    for _ in range(count):
        seq, x = random_seq(pool, x, longest)
        yield seq


NORM_POOL = [(0x41, 0x7A), (0xC0, 0x17F), (0x300, 0x36F), (0x300, 0x36F),
             (0x1100, 0x11FF), (0xAC00, 0xD7A3), (0x1E00, 0x1EFF),
             (0x900, 0x97F), (0x3040, 0x30FF), (0xFB00, 0xFB4F),
             (0xFF00, 0xFFEF), (0x1D150, 0x1D1C0), (0x2000, 0x206F),
             (0x5B0, 0x5C7), (0x1F00, 0x1FFF), (0x1161, 0x1175),
             (0x11A8, 0x11C2), (0x1100, 0x1112)]

CASE_POOL = [(0x41, 0x5A), (0x61, 0x7A), (0x20, 0x2F), (0x3A3, 0x3A3),
             (0x3A3, 0x3A3), (0x391, 0x3C9), (0x300, 0x30F), (0xDF, 0xDF),
             (0x130, 0x131), (0x2B0, 0x2C1), (0x345, 0x345), (0x1F80, 0x1FFF),
             (0xFB00, 0xFB06), (0x10400, 0x1044F), (0xAD, 0xAD), (0x27, 0x27),
             (0x2019, 0x2019), (0x1C4, 0x1CC), (0x13A0, 0x13FF), (0xAB70, 0xABBF)]

MARK_POOL = [(0x300, 0x36F), (0x591, 0x5C7), (0x64B, 0x65F), (0x1DC0, 0x1DFF),
             (0x20D0, 0x20F0), (0x300, 0x36F), (0x61, 0x7A)]

BYTE_POOL = [(0x00, 0x7F), (0x80, 0xBF), (0x80, 0xBF), (0xC0, 0xC2), (0xC2, 0xDF),
             (0xE0, 0xE0), (0xE1, 0xEC), (0xED, 0xED), (0xEE, 0xEF),
             (0xF0, 0xF0), (0xF1, 0xF3), (0xF4, 0xF4), (0xF5, 0xFF),
             (0x80, 0x8F), (0x90, 0x9F), (0xA0, 0xBF)]


def show(name, h):
    print("%-22s %X" % (name, h))


SCALARS = [cp for cp in range(0x110000) if not 0xD800 <= cp <= 0xDFFF]

for form in ("NFD", "NFC", "NFKD", "NFKC"):
    h = FNV0
    for cp in range(0x110000):
        h = hash_list(cps(ud.normalize(form, chr(cp))), h)
    show(form + " every codepoint", h)

for form in ("NFD", "NFC", "NFKD", "NFKC"):
    h = FNV0
    for seq in sequences(NORM_POOL, 20000):
        h = hash_list(cps(ud.normalize(form, "".join(map(chr, seq)))), h)
    show(form + " sequences", h)

for form in ("NFD", "NFC"):
    h = FNV0
    for seq in sequences(MARK_POOL, 20000, 40):
        h = hash_list(cps(ud.normalize(form, "".join(map(chr, seq)))), h)
    show(form + " mark runs", h)

for name, f in (("lower", str.lower), ("upper", str.upper), ("title", str.title),
                ("fold", str.casefold)):
    h = FNV0
    for cp in SCALARS:
        h = hash_list(cps(f(chr(cp))), h)
    show(name + " every codepoint", h)

for name, f in (("lower", str.lower), ("upper", str.upper), ("fold", str.casefold)):
    h = FNV0
    for seq in sequences(CASE_POOL, 20000, 8):
        h = hash_list(cps(f("".join(map(chr, seq)))), h)
    show(name + " sequences", h)


def lossy(b, h):
    h = hash_list(cps(b.decode("utf-8", "replace")), h)
    try:
        b.decode("utf-8")
        return mix(0, h)
    except UnicodeDecodeError as e:
        return mix(e.start + 1, h)


h = FNV0
for a in range(256):
    h = lossy(bytes([a]), h)
    for b in range(256):
        h = lossy(bytes([a, b]), h)
show("lossy 1 and 2 bytes", h)

h = FNV0
for seq in sequences(BYTE_POOL, 40000, 8):
    h = lossy(bytes(seq), h)
show("lossy sequences", h)

# codepoints that `widthWith {ambiguousWide = true}` widens: East_Asian_Width
# A, less those `width` already gives 0 (Mn, Me, Cf other than U+00AD, and
# U+1160-11FF)
print("%-22s %d" % ("ambiguous, widened", sum(
    1 for cp in SCALARS
    if ud.east_asian_width(chr(cp)) == "A"
    and (cp == 0xAD or ud.category(chr(cp)) not in ("Mn", "Me", "Cf"))
    and not 0x1160 <= cp <= 0x11FF)))

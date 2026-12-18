#!/usr/bin/env python3
"""Fill cardano-uplc-crypto/test/bls-vectors from the sources of the vectors.

Usage: bls-vectors.py <blst checkout> <cardano-base checkout>

The ten random-oracle vectors of the hash-to-curve draft that blst ships give
the point as affine coordinates. This script turns each point into the
compressed form the builtins return, so no expected byte is typed by hand.
That form is the x coordinate with the compression bit set, and the sign bit
set too when y is the larger of the two roots. The three files of
cardano-base's vectors are copied as they are.
"""
import json
import os
import shutil
import sys

P = 0x1A0111EA397FE69A4B1BA7B6434BACD764774B84F38512BF6730D2A0F6B0F6241EABFFFEB153FFFFB9FEFFFFFFFFAAAB
HALF = (P - 1) // 2

HERE = os.path.dirname(os.path.abspath(__file__))
DEST = os.path.join(HERE, "..", "cardano-uplc-crypto", "test", "bls-vectors")


def compress_g1(x, y):
    out = bytearray(x.to_bytes(48, "big"))
    out[0] |= 0x80 | (0x20 if y > HALF else 0)
    return bytes(out)


def compress_g2(x, y):
    # The coefficient of the second basis element comes first in both x and the
    # sign test; the pair is stored as (c0, c1).
    (x0, x1), (y0, y1) = x, y
    out = bytearray(x1.to_bytes(48, "big") + x0.to_bytes(48, "big"))
    larger = y1 > HALF if y1 != 0 else y0 > HALF
    out[0] |= 0x80 | (0x20 if larger else 0)
    return bytes(out)


def number(s):
    return int(s, 16)


def rows(path, g2):
    with open(path, encoding="utf-8") as f:
        suite = json.load(f)
    dst = suite["dst"].encode()
    for n, v in enumerate(suite["vectors"]):
        if g2:
            x = tuple(number(h) for h in v["P"]["x"].split(","))
            y = tuple(number(h) for h in v["P"]["y"].split(","))
            point = compress_g2(x, y)
        else:
            point = compress_g1(number(v["P"]["x"]), number(v["P"]["y"]))
        label = f"G{2 if g2 else 1} RO {n}"
        yield label, v["msg"].encode(), dst, point


def main():
    blst, base = sys.argv[1:3]
    dest = os.path.normpath(DEST)
    # LICENSE, NOTICE and SOURCE.md live in the same directory and are kept.
    shutil.rmtree(os.path.join(dest, "cardano-base"), ignore_errors=True)
    os.makedirs(os.path.join(dest, "cardano-base"))
    vectors = os.path.join(blst, "bindings", "vectors", "hash_to_curve")
    with open(os.path.join(dest, "hash-to-curve.tsv"), "w", newline="\n") as out:
        for name, g2 in (("BLS12381G1_XMD_SHA-256_SSWU_RO_.json", False), ("BLS12381G2_XMD_SHA-256_SSWU_RO_.json", True)):
            for label, msg, dst, point in rows(os.path.join(vectors, name), g2):
                out.write("\t".join([label, msg.hex(), dst.hex(), point.hex()]) + "\n")
    source = os.path.join(base, "cardano-crypto-class", "bls12-381-test-vectors", "test_vectors")
    for name in ("pairing_test_vectors", "ec_operations_test_vectors", "serde_test_vectors"):
        shutil.copyfile(os.path.join(source, name), os.path.join(dest, "cardano-base", name))
    print("wrote", dest)


main()

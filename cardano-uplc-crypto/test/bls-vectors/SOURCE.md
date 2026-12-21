# BLS12-381 test vectors

## cardano-base

`cardano-base/ec_operations_test_vectors`, `cardano-base/pairing_test_vectors`
and `cardano-base/serde_test_vectors` are copied unchanged from
`cardano-crypto-class/bls12-381-test-vectors/test_vectors` in
https://github.com/IntersectMBO/cardano-base, at commit
`c1e1ed8d7ae39c111c73fc5f59ac37ce5933b83c`. That repository is under the
Apache License, Version 2.0; `LICENSE` and `NOTICE` beside this file are its own.

## blst

`hash-to-curve.tsv` is derived from `bindings/vectors/hash_to_curve/*.json` in
https://github.com/supranational/blst, tag `v0.3.14` (commit `8c7db7fe8d2ce6e76dc398ebd4d475c0ec564355`), which
carries the vectors of the IETF hash-to-curve draft. The file regenerates byte
for byte from that tag's `BLS12381G1_XMD_SHA-256_SSWU_RO_.json` and
`BLS12381G2_XMD_SHA-256_SSWU_RO_.json` with `scripts/bls-vectors.py`, checked
with `cmp` on the script's output. blst is under the same licence, the
Apache License, Version 2.0, as `LICENSE` here. Each line holds the group and
suite, the case number, the message and the domain separation tag in hex, and
the expected compressed point.

# Changelog for `cardano-uplc-crypto`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).

## Unreleased

### Added

- `Cardano.UPLC.Crypto`, with `libraryChecks`: the Ed25519, ECDSA secp256k1
  and Schnorr secp256k1 verifiers for the machine in `cardano-uplc`, through
  libsodium and libsecp256k1
- `libraryBls`: the nineteen BLS12-381 operations for the machine, through
  blst, with the point checks, the hash-to-curve call and the multi-scalar
  multiplication that `cardano-crypto-class` makes
- `libraryParams`: `defaultParams` with `libraryChecks` and `libraryBls`
  filled in

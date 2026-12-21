# cardano-uplc-crypto

The three signature builtins of Plutus Core for `cardano-uplc`:
`verifyEd25519Signature`, `verifyEcdsaSecp256k1Signature` and
`verifySchnorrSecp256k1Signature`, and the nineteen BLS12-381 builtins. Argument
lengths and the other rules that need no library are in the core package. This
one gives the results, from libsodium, libsecp256k1 and blst, the C libraries
the Cardano node runs.

```haskell
import Cardano.UPLC.Crypto qualified as Crypto
import Cardano.UPLC.Machine (Params (..), SemanticsVariant (..), defaultParams, evaluateWith)

run = evaluateWith Crypto.libraryParams
```

`libraryParams` is `defaultParams` with `signatureChecks` and `blsOperations`
filled. Each can also be set on its own, or under another semantics variant:

```haskell
runUnderD =
  evaluateWith
    defaultParams
      { semanticsVariant = VariantD
      , signatureChecks = Crypto.libraryChecks
      , blsOperations = Just Crypto.libraryBls
      }
```

A `Params` that leaves `blsOperations` as `Nothing` still compiles. The
BLS12-381 builtins then answer `NotSupported` when they run, and so do the
signature builtins without `signatureChecks`.

The blst calls are `safe` foreign calls, as `cardano-crypto-class` makes them,
while the libsodium and libsecp256k1 calls, apart from `sodium_init`, are
`unsafe`. The evaluator runs off chain, in tests and in trial runs of
scripts, where the small saving of an `unsafe` call does not matter.

## System libraries

The package needs `pkg-config` and three libraries it can find:

- libsodium 1.0.18 or later. Ed25519 acceptance is libsodium's rule, not the
  specification's. It is the same from 1.0.18 to 1.0.22 and has changed on
  libsodium's unreleased `master`. The tests in
  `test/ed25519-edge-vectors.tsv` fail on a library that decides differently.
- libsecp256k1 0.3.2 or later, built with the `schnorrsig` and `extrakeys`
  modules. Distribution packages are often older; build it from source into a
  prefix and set `PKG_CONFIG_PATH` to its `lib/pkgconfig`.
- blst 0.3.14 or later, the version Plutus pins. blst installs no `pkg-config`
  file, so write a `libblst.pc` beside the library, as the workflow does. It
  needs `libblst.a`, `blst.h` and `blst_aux.h` in the prefix.

## Tests

This directory has its own `cabal.project`, so run cabal from here; the root
project builds the core alone.

`cabal test` in this directory runs 666 tests:

- the 83 signature cases of Plutus's conformance suite, in `test/conformance`;
- 74 chosen inputs: the ways a check fails or answers `False`, and valid
  signatures at the edges of its rules;
- three messages at or just past the 65,536-byte bound, each under the five
  semantics variants, 15 tests in all;
- 268 Ed25519 edge cases, with verdicts from libsodium as `cardano-crypto-class`
  links it;
- the 109 BLS12-381 cases of the same suite that the machine can run, in
  `test/conformance-bls`;
- 13 vectors: ten random-oracle vectors of the hash-to-curve draft and three
  of cardano-base's vector files, in `test/bls-vectors`, whose expected bytes
  `scripts/bls-vectors.py` in the repository computes or copies;
- 84 rows the conformance cases miss: the bounds on a scalar, a message and a
  domain separation tag, an x coordinate at the field's modulus, an
  out-of-range scalar past the end of the shorter list, and empty lists of the
  wrong type;
- `multiScalarMul` against a fold of single multiplications and additions, 20
  tests. Sixteen hold only pairs the operation keeps: at counts on both sides
  of the points where blst changes its method of multiplying (up to 65 pairs
  for G1 and 33 for G2), and at one more than a chunk of its conversion to
  affine (1,537 and 769). Four are lists of 100 and 1,000 that include the
  pairs it drops: scalars that reduce to zero and points at infinity.

## Continuous integration

`.github/workflows/cardano-uplc-crypto.yml` builds and tests on `ubuntu-latest`
and `macos-latest` with GHC 9.6.7 and 9.8.4, taking libsodium from the
distribution and building libsecp256k1 v0.3.2 and blst v0.3.14 from source
into `~/.local`, which is cached. The blst step checks the tag's commit hash
and writes the `libblst.pc` that blst does not ship. Windows is not tested:
MSYS2 packages libsodium but not libsecp256k1 or blst. A separate job checks
Haddock coverage, `@since` and `cabal check`.

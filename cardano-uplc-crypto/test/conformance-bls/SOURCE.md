# Conformance cases

These files come from `plutus-conformance/test-cases/uplc` in
https://github.com/IntersectMBO/plutus, at commit `02f74fb600737321c55600b0d2ead58ab45ff1f8`
(committed 2026-09-23, copied 2026-10-10).
Each case keeps its path below `test-cases/uplc`, and only its `.flat` input
and `.flat.expected` result are here. `test/Conformance.hs` runs them.

109 cases are here: those whose `.uplc` uses no builtin outside
`addInteger`, `andByteString`, `appendByteString`, `blake2b_224`, `blake2b_256`, `bls12_381_G1_add`, `bls12_381_G1_compress`, `bls12_381_G1_equal`, `bls12_381_G1_hashToGroup`, `bls12_381_G1_multiScalarMul`, `bls12_381_G1_neg`, `bls12_381_G1_scalarMul`, `bls12_381_G1_uncompress`, `bls12_381_G2_add`, `bls12_381_G2_compress`, `bls12_381_G2_equal`, `bls12_381_G2_hashToGroup`, `bls12_381_G2_multiScalarMul`, `bls12_381_G2_neg`, `bls12_381_G2_scalarMul`, `bls12_381_G2_uncompress`, `bls12_381_finalVerify`, `bls12_381_millerLoop`, `bls12_381_mulMlResult`, `byteStringToInteger`, `complementByteString`, `consByteString`, `countSetBits`, `divideInteger`, `equalsByteString`, `equalsInteger`, `expModInteger`, `findFirstSetBit`, `ifThenElse`, `indexByteString`, `integerToByteString`, `keccak_256`, `lengthOfByteString`, `lessThanByteString`, `lessThanEqualsByteString`, `lessThanEqualsInteger`, `lessThanInteger`, `modInteger`, `multiplyInteger`, `orByteString`, `quotientInteger`, `readBit`, `remainderInteger`, `replicateByte`, `ripemd_160`, `rotateByteString`, `sha2_256`, `sha3_256`, `shiftByteString`, `sliceByteString`, `subtractInteger`, `verifyEcdsaSecp256k1Signature`, `verifyEd25519Signature`, `verifySchnorrSecp256k1Signature`, `writeBits`, `xorByteString`, and no `constr` or `case`, and that use at least one of `bls12_381_G1_add`, `bls12_381_G1_compress`, `bls12_381_G1_equal`, `bls12_381_G1_hashToGroup`, `bls12_381_G1_multiScalarMul`, `bls12_381_G1_neg`, `bls12_381_G1_scalarMul`, `bls12_381_G1_uncompress`, `bls12_381_G2_add`, `bls12_381_G2_compress`, `bls12_381_G2_equal`, `bls12_381_G2_hashToGroup`, `bls12_381_G2_multiScalarMul`, `bls12_381_G2_neg`, `bls12_381_G2_scalarMul`, `bls12_381_G2_uncompress`, `bls12_381_finalVerify`, `bls12_381_millerLoop`, `bls12_381_mulMlResult` and have a `.flat`. The text-parser
cases have none; no otherwise qualifying case was left out for that.

## Licence

The files are under the Apache License, Version 2.0, in `LICENSE` beside this
one. The upstream `NOTICE` reads:

```
Copyright 2023 Input Output Global, Inc.

   Licensed under the Apache License, Version 2.0 (the "License");
   you may not use this file except in compliance with the License.
   You may obtain a copy of the License at

       http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS,
   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
   See the License for the specific language governing permissions and
   limitations under the License.
```

## Refreshing

```
scripts/conformance/refresh.py --dest cardano-uplc-crypto/test/conformance-bls --require bls12_381_G1_add --require bls12_381_G1_compress --require bls12_381_G1_equal --require bls12_381_G1_hashToGroup --require bls12_381_G1_multiScalarMul --require bls12_381_G1_neg --require bls12_381_G1_scalarMul --require bls12_381_G1_uncompress --require bls12_381_G2_add --require bls12_381_G2_compress --require bls12_381_G2_equal --require bls12_381_G2_hashToGroup --require bls12_381_G2_multiScalarMul --require bls12_381_G2_neg --require bls12_381_G2_scalarMul --require bls12_381_G2_uncompress --require bls12_381_finalVerify --require bls12_381_millerLoop --require bls12_381_mulMlResult <plutus checkout> <builtin name>...
```

Name every builtin the machine implements. The script empties this
directory and fills it again, so cases that no longer qualify disappear.

{- | The three BLS12-381 types a constant can hold: points of the two groups
and the result of a Miller loop.

Flat cannot carry one of these values, so no script on the chain holds one. A
script holds a point as compressed bytes and uncompresses it when it runs, and
an 'MlResult' exists only while a script runs. The constructors are hidden
here. "Cardano.UPLC.Bls.Internal" has them, for the package that implements
the operations.

@since 0.1.0
-}
module Cardano.UPLC.Bls (
  G1Element,
  G2Element,
  MlResult,
) where

import Cardano.UPLC.Bls.Internal (G1Element, G2Element, MlResult)

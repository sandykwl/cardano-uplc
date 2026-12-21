{- | The nineteen BLS12-381 builtins. The curve arithmetic comes from a
'BlsOperations' that a separate package supplies, and this module keeps the
rules that plutus-core keeps outside the library.

Arguments are unlifted left to right, and a list is checked against its
declared element type even when it is empty. A builtin whose operations are
missing is not run: it stops with 'Unsupported' when it saturates, unless an
argument already broke a rule here, in which case it fails as usual.

@since 0.1.0
-}
module Cardano.UPLC.Machine.Builtins.Bls (
  BlsOperations (..),
  runBls,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Cardano.UPLC.Bls (G1Element, G2Element, MlResult)
import Cardano.UPLC.Builtin (DefaultFun (..))
import Cardano.UPLC.Constant (Constant (..))
import Cardano.UPLC.Machine.Builtins.Error (BuiltinError (..))
import Cardano.UPLC.Machine.Builtins.Unlift qualified as U
import Cardano.UPLC.Machine.CekValue (CekValue (..))

{- | What the nineteen builtins compute, one function each, over the types of
"Cardano.UPLC.Bls". A library supplies them all together.

Every function must be total. An integer scalar may be any size, and the
library reduces it modulo the group order, so a negative scalar gives the
negation of the point its absolute value gives. The two multi-scalar functions
take the scalars and points already paired, and give the zero point for an
empty list.

The core checks these rules before it calls a function, so a library need not
repeat them:

* a hash-to-group domain separation tag is at most 255 bytes, in every
  variant;
* in variants D and E, the message is at most 65,536 bytes and a @scalarMul@
  scalar fits in 4,096 signed bits;
* every scalar of a multi-scalar call fits in 4,096 signed bits, in every
  variant, whether or not a point is paired with it.

They are plutus-core's rules, not the library's: blst itself takes a longer
tag and a larger scalar.

@since 0.1.0
-}
data BlsOperations = BlsOperations
  { -- | @bls12_381_G1_add@.
    --
    -- @since 0.1.0
    g1Add :: !(G1Element -> G1Element -> G1Element)
  , -- | @bls12_381_G1_neg@.
    --
    -- @since 0.1.0
    g1Neg :: !(G1Element -> G1Element)
  , -- | @bls12_381_G1_scalarMul@: the scalar, then the point.
    --
    -- @since 0.1.0
    g1ScalarMul :: !(Integer -> G1Element -> G1Element)
  , -- | @bls12_381_G1_equal@.
    --
    -- @since 0.1.0
    g1Equal :: !(G1Element -> G1Element -> Bool)
  , -- | @bls12_381_G1_compress@.
    --
    -- @since 0.1.0
    g1Compress :: !(G1Element -> ByteString)
  , -- | @bls12_381_G1_uncompress@. 'Nothing' for bytes that are not a point
    -- of the group, which is an evaluation failure.
    --
    -- @since 0.1.0
    g1Uncompress :: !(ByteString -> Maybe G1Element)
  , -- | @bls12_381_G1_hashToGroup@: the message, then the domain separation
    -- tag.
    --
    -- @since 0.1.0
    g1HashToGroup :: !(ByteString -> ByteString -> G1Element)
  , -- | @bls12_381_G1_multiScalarMul@: the scalar and point lists paired up, a
    -- scalar first in each pair. The longer list loses its tail, as in
    -- plutus-core.
    --
    -- @since 0.1.0
    g1MultiScalarMul :: !([(Integer, G1Element)] -> G1Element)
  , -- | @bls12_381_G2_add@.
    --
    -- @since 0.1.0
    g2Add :: !(G2Element -> G2Element -> G2Element)
  , -- | @bls12_381_G2_neg@.
    --
    -- @since 0.1.0
    g2Neg :: !(G2Element -> G2Element)
  , -- | @bls12_381_G2_scalarMul@: the scalar, then the point.
    --
    -- @since 0.1.0
    g2ScalarMul :: !(Integer -> G2Element -> G2Element)
  , -- | @bls12_381_G2_equal@.
    --
    -- @since 0.1.0
    g2Equal :: !(G2Element -> G2Element -> Bool)
  , -- | @bls12_381_G2_compress@.
    --
    -- @since 0.1.0
    g2Compress :: !(G2Element -> ByteString)
  , -- | @bls12_381_G2_uncompress@. 'Nothing' for bytes that are not a point
    -- of the group.
    --
    -- @since 0.1.0
    g2Uncompress :: !(ByteString -> Maybe G2Element)
  , -- | @bls12_381_G2_hashToGroup@: the message, then the domain separation
    -- tag.
    --
    -- @since 0.1.0
    g2HashToGroup :: !(ByteString -> ByteString -> G2Element)
  , -- | @bls12_381_G2_multiScalarMul@: the scalar and point lists paired up, a
    -- scalar first in each pair. The longer list loses its tail, as in
    -- plutus-core.
    --
    -- @since 0.1.0
    g2MultiScalarMul :: !([(Integer, G2Element)] -> G2Element)
  , -- | @bls12_381_millerLoop@: the G1 point, then the G2 point.
    --
    -- @since 0.1.0
    millerLoop :: !(G1Element -> G2Element -> MlResult)
  , -- | @bls12_381_mulMlResult@.
    --
    -- @since 0.1.0
    mulMlResult :: !(MlResult -> MlResult -> MlResult)
  , -- | @bls12_381_finalVerify@.
    --
    -- @since 0.1.0
    finalVerify :: !(MlResult -> MlResult -> Bool)
  }

-- | Run one of the nineteen builtins; any other is 'Unsupported'. The flag
-- says whether the variant is D or E.
runBls :: Bool -> Maybe BlsOperations -> DefaultFun -> [CekValue] -> Either BuiltinError CekValue
runBls limited ops f args = case (f, args) of
  (Bls12_381_G1_add, [x, y]) -> do
    a <- U.g1 x
    b <- U.g1 y
    result CBLS12_381_G1_Element (\o -> g1Add o a b)
  (Bls12_381_G1_neg, [x]) -> do
    a <- U.g1 x
    result CBLS12_381_G1_Element (\o -> g1Neg o a)
  (Bls12_381_G1_scalarMul, [s, x]) -> do
    n <- U.integer s
    a <- U.g1 x
    scalarCheck [n]
    result CBLS12_381_G1_Element (\o -> g1ScalarMul o n a)
  (Bls12_381_G1_equal, [x, y]) -> do
    a <- U.g1 x
    b <- U.g1 y
    result CBool (\o -> g1Equal o a b)
  (Bls12_381_G1_compress, [x]) -> do
    a <- U.g1 x
    result CByteString (\o -> g1Compress o a)
  (Bls12_381_G1_uncompress, [x]) -> do
    bytes <- U.byteString x
    uncompressed CBLS12_381_G1_Element g1Uncompress bytes
  (Bls12_381_G1_hashToGroup, [m, d]) -> do
    (msg, dst) <- hashArguments m d
    result CBLS12_381_G1_Element (\o -> g1HashToGroup o msg dst)
  (Bls12_381_G1_multiScalarMul, [s, x]) -> do
    ns <- U.integerList s
    ps <- U.g1List x
    multiScalarCheck ns
    result CBLS12_381_G1_Element (\o -> g1MultiScalarMul o (zip ns ps))
  (Bls12_381_G2_add, [x, y]) -> do
    a <- U.g2 x
    b <- U.g2 y
    result CBLS12_381_G2_Element (\o -> g2Add o a b)
  (Bls12_381_G2_neg, [x]) -> do
    a <- U.g2 x
    result CBLS12_381_G2_Element (\o -> g2Neg o a)
  (Bls12_381_G2_scalarMul, [s, x]) -> do
    n <- U.integer s
    a <- U.g2 x
    scalarCheck [n]
    result CBLS12_381_G2_Element (\o -> g2ScalarMul o n a)
  (Bls12_381_G2_equal, [x, y]) -> do
    a <- U.g2 x
    b <- U.g2 y
    result CBool (\o -> g2Equal o a b)
  (Bls12_381_G2_compress, [x]) -> do
    a <- U.g2 x
    result CByteString (\o -> g2Compress o a)
  (Bls12_381_G2_uncompress, [x]) -> do
    bytes <- U.byteString x
    uncompressed CBLS12_381_G2_Element g2Uncompress bytes
  (Bls12_381_G2_hashToGroup, [m, d]) -> do
    (msg, dst) <- hashArguments m d
    result CBLS12_381_G2_Element (\o -> g2HashToGroup o msg dst)
  (Bls12_381_G2_multiScalarMul, [s, x]) -> do
    ns <- U.integerList s
    ps <- U.g2List x
    multiScalarCheck ns
    result CBLS12_381_G2_Element (\o -> g2MultiScalarMul o (zip ns ps))
  (Bls12_381_millerLoop, [x, y]) -> do
    a <- U.g1 x
    b <- U.g2 y
    result CBLS12_381_MlResult (\o -> millerLoop o a b)
  (Bls12_381_mulMlResult, [x, y]) -> do
    a <- U.mlResult x
    b <- U.mlResult y
    result CBLS12_381_MlResult (\o -> mulMlResult o a b)
  (Bls12_381_finalVerify, [x, y]) -> do
    a <- U.mlResult x
    b <- U.mlResult y
    result CBool (\o -> finalVerify o a b)
  _ -> Left Unsupported
  where
    result :: (r -> Constant) -> (BlsOperations -> r) -> Either BuiltinError CekValue
    result wrap run = maybe (Left Unsupported) (Right . VCon . wrap . run) ops

    uncompressed wrap pick bytes = case ops of
      Nothing -> Left Unsupported
      Just o -> maybe (Left Failed) (Right . VCon . wrap) (pick o bytes)

    -- The message is unlifted before the tag. In D and E plutus-core reads
    -- the message as a CByteString, which bounds it at 65,536 bytes, and the
    -- tag as a plain bytestring.
    hashArguments m d = do
      msg <- U.byteString m
      if limited && BS.length msg > 65536
        then Left Failed
        else do
          dst <- U.byteString d
          if BS.length dst > 255 then Left Failed else Right (msg, dst)

    -- D and E bound the scalar of a single multiplication.
    scalarCheck ns
      | limited && not (all scalarInBounds ns) = Left Failed
      | otherwise = Right ()

    -- The multi-scalar functions bound every scalar in every variant, before
    -- the lists are paired.
    multiScalarCheck ns
      | all scalarInBounds ns = Right ()
      | otherwise = Left Failed

-- Signed 4,096 bits, which plutus-core's messages call 512 bytes.
scalarInBounds :: Integer -> Bool
scalarInBounds n = n >= negate limit && n < limit
  where
    limit = 2 ^ (4095 :: Int)

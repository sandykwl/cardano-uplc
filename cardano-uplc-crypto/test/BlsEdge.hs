{- Rows that the conformance cases do not reach, each run through the machine
with the operations of this package.

Points are made by the operations, and a result that is a point is compared as
compressed bytes, so no expected point is written in this file.
-}
module BlsEdge (blsEdgeTests) where

import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Cardano.UPLC.Bls.Internal (G1Element, G2Element)
import Cardano.UPLC.Builtin (DefaultFun (..))
import Cardano.UPLC.Constant (Constant (..))
import Cardano.UPLC.Crypto qualified as Crypto
import Cardano.UPLC.Machine (BlsOperations (..), EvalError (..), Params (..), SemanticsVariant (..), evaluateWith)
import Cardano.UPLC.Name (DeBruijn)
import Cardano.UPLC.Term (Term (..))
import Cardano.UPLC.Ty (Ty (..))
import Msm (groupOrder)

ops :: BlsOperations
ops = Crypto.libraryBls

type T = Term DeBruijn ()

-- | What a program came to, in the terms the rows care about.
data Outcome
  = Failed
  | WrongType
  | Bytes ByteString
  | Other String
  deriving stock (Eq, Show)

outcome :: Either EvalError T -> Outcome
outcome = \case
  Left (BuiltinFailure _) -> Failed
  Left (BuiltinArgumentType _) -> WrongType
  Right (Constant _ (CByteString b)) -> Bytes b
  r -> Other (show r)

run :: SemanticsVariant -> T -> Outcome
run v = outcome . evaluateWith (Params v Crypto.libraryChecks (Just ops))

app :: DefaultFun -> [T] -> T
app f = foldl (Apply ()) (Builtin () f)

con :: Constant -> T
con = Constant ()

str :: ByteString -> T
str = con . CByteString

int :: Integer -> T
int = con . CInteger

variants :: [SemanticsVariant]
variants = [minBound .. maxBound]

-- | D and E are the variants that bound their arguments.
bounded :: SemanticsVariant -> Bool
bounded v = v `elem` [VariantD, VariantE]

-- | A point of each group, hashed from fixed bytes.
point1 :: G1Element
point1 = g1HashToGroup ops (BS.pack [1]) (BS.pack [2])

point2 :: G2Element
point2 = g2HashToGroup ops (BS.pack [1]) (BS.pack [2])

g1Value :: G1Element -> T
g1Value = con . CBLS12_381_G1_Element

blsEdgeTests :: TestTree
blsEdgeTests =
  testGroup
    "BLS12-381 edge rows"
    [scalarBound, messageBound, tagBound, coordinateNotBelowModulus, scalarPastTheList, wrongListTypes]

bit :: Int -> Integer
bit k = 1 `shiftL` k

-- A scalar of 4,096 signed bits is accepted in every variant. One more bit
-- fails in D and E and is reduced in A to C. The expected point is made from
-- the scalar reduced by the group order, so a wrong reduction in the operation
-- shows.
scalarBound :: TestTree
scalarBound =
  testGroup "scalarMul bound" $
    [ testCase (show v <> ", " <> name) $
        run v (app Bls12_381_G1_compress [app Bls12_381_G1_scalarMul [int n, g1Value point1]]) @?= expected
    | v <- variants
    , (name, n) <-
        [ ("2^4095 - 1", bit 4095 - 1)
        , ("-2^4095", negate (bit 4095))
        , ("2^4095", bit 4095)
        , ("-2^4095 - 1", negate (bit 4095) - 1)
        ]
    , let outside = n >= bit 4095 || n < negate (bit 4095)
          expected
            | bounded v && outside = Failed
            | otherwise = Bytes (g1Compress ops (g1ScalarMul ops (n `mod` groupOrder) point1))
    ]

-- A message of 65,536 bytes is accepted in every variant and one more byte
-- fails in D and E.
messageBound :: TestTree
messageBound =
  testGroup "hashToGroup message bound" $
    [ testCase (show v <> ", G" <> show g <> ", " <> show size <> " bytes") $
        run v (hashCall g (BS.replicate size 0x61) tag) @?= expected
    | v <- variants
    , g <- [1, 2 :: Int]
    , size <- [65536, 65537]
    , let expected
            | bounded v && size > 65536 = Failed
            | otherwise = Bytes (hashed g (BS.replicate size 0x61) tag)
    ]
  where
    tag = BS.pack [7]

-- A domain separation tag of 255 bytes is accepted and 256 fails, in every
-- variant.
tagBound :: TestTree
tagBound =
  testGroup "hashToGroup tag bound" $
    [ testCase (show v <> ", G" <> show g <> ", " <> show size <> " bytes") $
        run v (hashCall g msg (BS.replicate size 0x62)) @?= expected
    | v <- variants
    , g <- [1, 2 :: Int]
    , size <- [255, 256]
    , let expected
            | size > 255 = Failed
            | otherwise = Bytes (hashed g msg (BS.replicate size 0x62))
    ]
  where
    msg = BS.pack [3]

hashCall :: Int -> ByteString -> ByteString -> T
hashCall g msg tag = app (if g == 1 then Bls12_381_G1_hashToGroup else Bls12_381_G2_hashToGroup) [str msg, str tag]
  `compressed` g

compressed :: T -> Int -> T
compressed t g = app (if g == 1 then Bls12_381_G1_compress else Bls12_381_G2_compress) [t]

hashed :: Int -> ByteString -> ByteString -> ByteString
hashed 1 msg tag = g1Compress ops (g1HashToGroup ops msg tag)
hashed _ msg tag = g2Compress ops (g2HashToGroup ops msg tag)

-- The modulus of the field the coordinates live in.
modulus :: Integer
modulus = 0x1a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaaab

bigEndian48 :: Integer -> ByteString
bigEndian48 n = BS.pack [fromIntegral (n `div` (256 ^ i)) | i <- [47, 46 .. 0 :: Int]]

-- | The 48 bytes of a coordinate with the flag bits of another encoding.
withFlagsOf :: ByteString -> Integer -> ByteString
withFlagsOf original x = case (BS.uncons original, BS.uncons (bigEndian48 x)) of
  (Just (o, _), Just (b, rest)) -> BS.cons (b .|. (o .&. 0xe0)) rest
  _ -> error "empty encoding"

-- An x coordinate equal to the modulus, or just above it, is not a point
-- whatever the other bits say; the unchanged encoding is.
coordinateNotBelowModulus :: TestTree
coordinateNotBelowModulus =
  testGroup
    "x not below the modulus"
    [ testCase "G1, unchanged" $ run VariantE (back1 original1) @?= Bytes original1
    , testCase "G1, x = q" $ run VariantE (back1 (withFlagsOf original1 modulus)) @?= Failed
    , testCase "G1, x = q + 1" $ run VariantE (back1 (withFlagsOf original1 (modulus + 1))) @?= Failed
    , testCase "G2, unchanged" $ run VariantE (back2 original2) @?= Bytes original2
    , testCase "G2, imaginary part = q" $ run VariantE (back2 (withFlagsOf original2 modulus <> BS.drop 48 original2)) @?= Failed
    , testCase "G2, real part = q" $ run VariantE (back2 (BS.take 48 original2 <> bigEndian48 modulus)) @?= Failed
    ]
  where
    original1 = g1Compress ops point1
    original2 = g2Compress ops point2
    back1 b = app Bls12_381_G1_compress [app Bls12_381_G1_uncompress [str b]]
    back2 b = app Bls12_381_G2_compress [app Bls12_381_G2_uncompress [str b]]

-- A scalar out of range is refused although it is paired with no point.
scalarPastTheList :: TestTree
scalarPastTheList =
  testGroup "multiScalarMul, scalar past the shorter list" $
    [ testCase (show v <> ", " <> name) $ run v (app Bls12_381_G1_compress [call scalars points]) @?= expected
    | v <- variants
    , (name, scalars, points, expected) <-
        [ ("in range", [1, bit 4095 - 1], [point1], Bytes (g1Compress ops point1))
        , ("out of range", [1, bit 5000], [point1], Failed)
        , ("no points", [bit 5000], [], Failed)
        ]
    ]
  where
    call scalars points =
      app
        Bls12_381_G1_multiScalarMul
        [ con (CList TyInteger (map CInteger scalars))
        , con (CList TyBLS12_381_G1_Element (map CBLS12_381_G1_Element points))
        ]

-- An empty list still has an element type, and the wrong one is an error of
-- type, not an empty sum.
wrongListTypes :: TestTree
wrongListTypes =
  testGroup
    "multiScalarMul, empty lists"
    [ testCase "integers and points" $ run VariantE (call TyInteger TyBLS12_381_G1_Element) @?= Bytes zero
    , testCase "bytestrings as scalars" $ run VariantE (call TyByteString TyBLS12_381_G1_Element) @?= WrongType
    , testCase "integers as points" $ run VariantE (call TyInteger TyInteger) @?= WrongType
    ]
  where
    call s p = app Bls12_381_G1_compress [app Bls12_381_G1_multiScalarMul [con (CList s []), con (CList p [])]]
    zero = BS.cons 0xc0 (BS.replicate 47 0)

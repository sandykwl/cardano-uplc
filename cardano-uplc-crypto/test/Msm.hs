{- Multi-scalar multiplication against a fold of single multiplications and
additions.

The operation drops a pair whose scalar reduces to zero or whose point is
infinity before it calls blst, so blst's method depends on the number of live
pairs, not on the length of the list. blst 0.3.14 takes its windowed path for
G1 up to 64 live pairs and for G2 up to 32, and Pippenger's algorithm beyond.
The boundary cases therefore hold only live pairs, at counts on both sides of
each limit: none, one, two, 31 to 33 and, for G1, 64 and 65. blst also
converts the points to affine in chunks, of 1,536 for G1 and 768 for G2, so
one more case for each group has one live pair more than a chunk.

The mixed cases, lists of 100 and 1,000, also hold the pairs the operation
drops (zero scalars, scalars that are a multiple of the group order, and points
at infinity) and scalars it reduces (negative ones and ones larger than the
group order).
-}
module Msm (msmTests, groupOrder) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Cardano.UPLC.Crypto qualified as Crypto
import Cardano.UPLC.Machine (BlsOperations (..))

ops :: BlsOperations
ops = Crypto.libraryBls

-- | The order of the group, as @scalarPeriod@ in cardano-crypto-class 2.6.0.0.
groupOrder :: Integer
groupOrder = 0x73eda753299d7d483339d80809a1d80553bda402fffe5bfeffffffff00000001

-- | Live pairs on both sides of blst's limits for each group, then one more
-- than a chunk of its conversion to affine.
g1Counts, g2Counts :: [Int]
g1Counts = [0, 1, 2, 31, 32, 33, 64, 65, 1537]
g2Counts = [0, 1, 2, 31, 32, 33, 769]

-- | The lengths of the lists that keep the pairs the operation drops.
mixedLengths :: [Int]
mixedLengths = [100, 1000]

msmTests :: TestTree
msmTests =
  testGroup "multiScalarMul against a fold" $
    [ testCase ("G1, " <> show n <> " live pairs") (isLive (live n) >> g1Case (live n)) | n <- g1Counts ]
      <> [ testCase ("G2, " <> show n <> " live pairs") (isLive (live n) >> g2Case (live n)) | n <- g2Counts ]
      <> [ testCase ("G1, mixed, n = " <> show n) (g1Case (mixed n)) | n <- mixedLengths ]
      <> [ testCase ("G2, mixed, n = " <> show n) (g2Case (mixed n)) | n <- mixedLengths ]

-- | The plan has no pair that the operation would drop, so the count in the
-- test's name is the count blst sees.
isLive :: Plan -> IO ()
isLive plan = assertBool "a pair would be dropped" (all ok plan)
  where
    ok (s, m) = s `mod` groupOrder /= 0 && m /= Nothing

-- | Scalars and the choice of point for each pair: 'Nothing' is infinity.
type Plan = [(Integer, Maybe Int)]

-- | A repeatable run of scalars: a linear congruential generator on 512 bits,
-- cut to a size that depends on the position.
raw :: Int -> [(Int, Integer)]
raw n = take n (zip [0 ..] (drop 1 (iterate step 12345)))
  where
    step x = (x * 6364136223846793005 + 1442695040888963407) `mod` (2 ^ (512 :: Int))

cut :: Int -> Integer -> Integer
cut i x = x `mod` (2 ^ (1 + (i * 37) `mod` 400))

-- | Live pairs only: every scalar is non-zero modulo the group order, every
-- third is negative, and no point is infinity.
live :: Int -> Plan
live n = [(sign i (1 + cut i x), Just i) | (i, x) <- raw n]
  where
    sign i v = if i `mod` 3 == 2 then negate v else v

-- | Every seventh scalar is zero and every thirteenth a multiple of the group
-- order, every third is negative, and every eleventh point is infinity.
mixed :: Int -> Plan
mixed n = [(scalar i x, if i `mod` 11 == 10 then Nothing else Just i) | (i, x) <- raw n]
  where
    scalar i x
      | i `mod` 7 == 6 = 0
      | i `mod` 13 == 5 = groupOrder * (1 + cut i x)
      | i `mod` 3 == 2 = negate (cut i x)
      | otherwise = cut i x

message :: Int -> ByteString
message i = BC.pack ("msm point " <> show i)

tag :: ByteString
tag = BC.pack "msm test"

-- | The point at infinity: the compressed form is 0xc0 and zeros.
infinity :: Int -> ByteString
infinity size = BS.cons 0xc0 (BS.replicate (size - 1) 0)

g1Case :: Plan -> IO ()
g1Case plan = g1Compress ops (g1MultiScalarMul ops (zip ss ps)) @?= g1Compress ops folded
  where
    ss = map fst plan
    ps = [maybe zero (\i -> g1HashToGroup ops (message i) tag) m | (_, m) <- plan]
    zero = maybe (error "zero") id (g1Uncompress ops (infinity 48))
    folded = foldl (g1Add ops) zero (zipWith (g1ScalarMul ops) ss ps)

g2Case :: Plan -> IO ()
g2Case plan = g2Compress ops (g2MultiScalarMul ops (zip ss ps)) @?= g2Compress ops folded
  where
    ss = map fst plan
    ps = [maybe zero (\i -> g2HashToGroup ops (message i) tag) m | (_, m) <- plan]
    zero = maybe (error "zero") id (g2Uncompress ops (infinity 96))
    folded = foldl (g2Add ops) zero (zipWith (g2ScalarMul ops) ss ps)

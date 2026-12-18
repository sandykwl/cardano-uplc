{- Known answers for the BLS12-381 operations that do not come from
plutus-core: the random-oracle vectors of the hash-to-curve draft, and the
vectors that cardano-base tests its blst bindings with.

The files are written by scripts/bls-vectors.py, at the root of the source
repository. The hash-to-curve file holds the draft's points converted to the
compressed form by that script, one vector to a line, as a label, the message,
the domain separation tag and the point, in hex, separated by tabs. The
cardano-base files hold one hex string to a line.
-}
module Vectors (vectorTests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Cardano.UPLC.Bls.Internal (G1Element, G2Element)
import Cardano.UPLC.Crypto qualified as Crypto
import Cardano.UPLC.Machine (BlsOperations (..))
import Hex (hex)

ops :: BlsOperations
ops = Crypto.libraryBls

directory :: FilePath
directory = "test/bls-vectors/"

vectorTests :: IO TestTree
vectorTests = do
  hashed <- hashToCurve
  pure . testGroup "BLS12-381 vectors" $ [hashed, pairings, operations, refusals]

-- Hash to curve ---------------------------------------------------------

hashToCurve :: IO TestTree
hashToCurve = do
  rows <- map (BC.split '\t') . BC.lines <$> BS.readFile (directory <> "hash-to-curve.tsv")
  pure . testGroup "Hash to curve, random oracle" $
    if null rows
      then [testCase "the file holds vectors" (assertFailure "hash-to-curve.tsv holds no vector")]
      else map one rows
  where
    one = \case
      [label, msg, dst, point]
        | BC.pack "G1" `BS.isPrefixOf` label -> named label (g1Compress ops (g1HashToGroup ops (bytes msg) (bytes dst)) @?= bytes point)
        | otherwise -> named label (g2Compress ops (g2HashToGroup ops (bytes msg) (bytes dst)) @?= bytes point)
      _ -> testCase "malformed line" (assertFailure "malformed line")
    named label = testCase (BC.unpack label)

bytes :: ByteString -> ByteString
bytes = hex . BC.unpack

-- cardano-base ----------------------------------------------------------

-- | The lines of one of the files, as bytes.
loaded :: String -> IO [ByteString]
loaded name = map bytes . BC.lines <$> BS.readFile (directory <> "cardano-base/" <> name)

g1Of :: ByteString -> G1Element
g1Of b = maybe (error "G1 vector does not uncompress") id (g1Uncompress ops b)

g2Of :: ByteString -> G2Element
g2Of b = maybe (error "G2 vector does not uncompress") id (g2Uncompress ops b)

pairings :: TestTree
pairings = testCase "pairing_test_vectors" $ do
  ls <- loaded "pairing_test_vectors"
  case ls of
    [p, aP, bP, apbP, axbP, q, aQ, bQ, apbQ, axbQ] -> do
      let ml x y = millerLoop ops (g1Of x) (g2Of y)
          same x y = finalVerify ops x y @?= True
      same (ml aP q) (ml p aQ)
      same (ml aP bQ) (ml bP aQ)
      same (ml aP bQ) (ml axbP q)
      same (mulMlResult ops (ml aP q) (ml bP q)) (ml apbP q)
      same (ml aP bQ) (ml p axbQ)
      same (mulMlResult ops (ml p aQ) (ml p bQ)) (ml p apbQ)
      -- Not equal: e(aP, Q) against e(bP, Q), which differ because a and b do.
      finalVerify ops (ml aP q) (ml bP q) @?= False
    _ -> assertFailure "expected ten lines"

-- | The scalar of the file's multiplication, as cardano-base's own test of
-- these vectors has it (@Test.Crypto.EllipticCurve@).
scalar :: Integer
scalar = 0x40df499974f62e2f268cd5096b0d952073900054122ffce0a27c9d96932891a5

operations :: TestTree
operations = testCase "ec_operations_test_vectors" $ do
  ls <- loaded "ec_operations_test_vectors"
  case ls of
    [p1, q1, add1, sub1, mul1, neg1, p2, q2, add2, sub2, mul2, neg2] -> do
      let (a, b) = (g1Of p1, g1Of q1)
      g1Compress ops (g1Add ops a b) @?= add1
      g1Compress ops (g1Add ops a (g1Neg ops b)) @?= sub1
      g1Compress ops (g1ScalarMul ops scalar b) @?= mul1
      g1Compress ops (g1Neg ops a) @?= neg1
      let (c, d) = (g2Of p2, g2Of q2)
      g2Compress ops (g2Add ops c d) @?= add2
      g2Compress ops (g2Add ops c (g2Neg ops d)) @?= sub2
      g2Compress ops (g2ScalarMul ops scalar d) @?= mul2
      g2Compress ops (g2Neg ops c) @?= neg2
    _ -> assertFailure "expected twelve lines"

-- | Points off the curve and out of the group, compressed and not. The
-- uncompressed forms are the wrong length for @uncompress@.
refusals :: TestTree
refusals = testCase "serde_test_vectors" $ do
  ls <- loaded "serde_test_vectors"
  case ls of
    [g1Unc, g1NotOnCurve, g1NotInGroup, g1Unc', g2Unc, g2NotOnCurve, g2NotInGroup, g2Unc'] -> do
      mapM_ (\b -> fmap show (g1Uncompress ops b) @?= Nothing) [g1Unc, g1NotOnCurve, g1NotInGroup, g1Unc']
      mapM_ (\b -> fmap show (g2Uncompress ops b) @?= Nothing) [g2Unc, g2NotOnCurve, g2NotInGroup, g2Unc']
    _ -> assertFailure "expected eight lines"

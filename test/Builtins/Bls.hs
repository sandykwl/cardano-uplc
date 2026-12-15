{- Tests for the rules the core keeps for the nineteen BLS12-381 builtins,
with a stub in place of a library.

A stub whose functions are @error@ proves a rule fired first: the machine
would crash if it asked. The curve arithmetic is the library's, and is tested
where the library is. The other stub answers with text that records what it
was given, so a wrong argument order shows.
-}
module Builtins.Bls (blsTests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Cardano.UPLC.Bls.Internal (G1Element (..), G2Element (..), MlResult (..))
import Cardano.UPLC.Builtin (DefaultFun (..))
import Cardano.UPLC.Constant (Constant (..))
import Cardano.UPLC.Machine (
  BlsOperations (..),
  EvalError (..),
  Params (..),
  SemanticsVariant (..),
  defaultParams,
  evaluate,
  evaluateWith,
 )
import Cardano.UPLC.Name (DeBruijn)
import Cardano.UPLC.Term (Term (..))
import Cardano.UPLC.Ty (Ty (..))

blsTests :: TestTree
blsTests =
  testGroup
    "BLS12-381 builtins"
    [ withoutOperations
    , answers
    , structural
    , dstLimit
    , messageLimit
    , scalarMulBound
    , multiScalarMulBound
    , pairsTruncate
    ]

type T = Term DeBruijn ()

call :: DefaultFun -> [T] -> T
call f = foldl (Apply ()) (Builtin () f)

int :: Integer -> T
int = Constant () . CInteger

bs :: ByteString -> T
bs = Constant () . CByteString

bytes :: Int -> T
bytes n = bs (BS.replicate n 7)

g1 :: String -> T
g1 = Constant () . CBLS12_381_G1_Element . G1Element . BC.pack

g2 :: String -> T
g2 = Constant () . CBLS12_381_G2_Element . G2Element . BC.pack

ml :: String -> T
ml = Constant () . CBLS12_381_MlResult . MlResult . BC.pack

list :: Ty -> [T] -> T
list ty xs = Constant () (CList ty [c | Constant () c <- xs])

g1s :: [String] -> T
g1s = list TyBLS12_381_G1_Element . map g1

g2s :: [String] -> T
g2s = list TyBLS12_381_G2_Element . map g2

ints :: [Integer] -> T
ints = list TyInteger . map int

allVariants :: [SemanticsVariant]
allVariants = [minBound .. maxBound]

under :: SemanticsVariant -> BlsOperations -> T -> Either EvalError T
under v ops = evaluateWith defaultParams {semanticsVariant = v, blsOperations = Just ops}

failure :: T -> Either EvalError T
failure t = Left (BuiltinFailure t)

mismatch :: T -> Either EvalError T
mismatch t = Left (BuiltinArgumentType t)

-- Every function crashes when asked.
neverAsked :: BlsOperations
neverAsked =
  BlsOperations
    { g1Add = \_ _ -> asked
    , g1Neg = \_ -> asked
    , g1ScalarMul = \_ _ -> asked
    , g1Equal = \_ _ -> asked
    , g1Compress = \_ -> asked
    , g1Uncompress = \_ -> asked
    , g1HashToGroup = \_ _ -> asked
    , g1MultiScalarMul = \_ -> asked
    , g2Add = \_ _ -> asked
    , g2Neg = \_ -> asked
    , g2ScalarMul = \_ _ -> asked
    , g2Equal = \_ _ -> asked
    , g2Compress = \_ -> asked
    , g2Uncompress = \_ -> asked
    , g2HashToGroup = \_ _ -> asked
    , g2MultiScalarMul = \_ -> asked
    , millerLoop = \_ _ -> asked
    , mulMlResult = \_ _ -> asked
    , finalVerify = \_ _ -> asked
    }
  where
    asked :: a
    asked = error "the library was asked"

-- Each function answers with its own name and what it was given. The bytes
-- "bad" are the one input that does not uncompress.
recording :: BlsOperations
recording =
  BlsOperations
    { g1Add = \(G1Element a) (G1Element b) -> G1Element (tag "add" [a, b])
    , g1Neg = \(G1Element a) -> G1Element (tag "neg" [a])
    , g1ScalarMul = \n (G1Element a) -> G1Element (tag "mul" [shown n, a])
    , g1Equal = (==)
    , g1Compress = \(G1Element a) -> tag "compress" [a]
    , g1Uncompress = \b -> if b == BC.pack "bad" then Nothing else Just (G1Element (tag "uncompress" [b]))
    , g1HashToGroup = \m d -> G1Element (tag "hash" [m, d])
    , g1MultiScalarMul = \pairs -> G1Element (tag "msm" [shown (map fst pairs), BS.intercalate (BC.pack ",") [a | (_, G1Element a) <- pairs]])
    , g2Add = \(G2Element a) (G2Element b) -> G2Element (tag "add" [a, b])
    , g2Neg = \(G2Element a) -> G2Element (tag "neg" [a])
    , g2ScalarMul = \n (G2Element a) -> G2Element (tag "mul" [shown n, a])
    , g2Equal = (==)
    , g2Compress = \(G2Element a) -> tag "compress" [a]
    , g2Uncompress = \b -> if b == BC.pack "bad" then Nothing else Just (G2Element (tag "uncompress" [b]))
    , g2HashToGroup = \m d -> G2Element (tag "hash" [m, d])
    , g2MultiScalarMul = \pairs -> G2Element (tag "msm" [shown (map fst pairs), BS.intercalate (BC.pack ",") [a | (_, G2Element a) <- pairs]])
    , millerLoop = \(G1Element a) (G2Element b) -> MlResult (tag "miller" [a, b])
    , mulMlResult = \(MlResult a) (MlResult b) -> MlResult (tag "mulMl" [a, b])
    , finalVerify = (==)
    }
  where
    tag name parts = BS.intercalate (BC.pack " ") (BC.pack name : parts)
    shown :: Show a => a -> ByteString
    shown = BC.pack . show

-- The nineteen builtins, each with arguments of the right types.
saturated :: [(DefaultFun, [T])]
saturated =
  [ (Bls12_381_G1_add, [g1 "a", g1 "b"])
  , (Bls12_381_G1_neg, [g1 "a"])
  , (Bls12_381_G1_scalarMul, [int 3, g1 "a"])
  , (Bls12_381_G1_equal, [g1 "a", g1 "b"])
  , (Bls12_381_G1_compress, [g1 "a"])
  , (Bls12_381_G1_uncompress, [bs (BC.pack "x")])
  , (Bls12_381_G1_hashToGroup, [bs (BC.pack "m"), bs (BC.pack "d")])
  , (Bls12_381_G1_multiScalarMul, [ints [1, 2], g1s ["a", "b"]])
  , (Bls12_381_G2_add, [g2 "a", g2 "b"])
  , (Bls12_381_G2_neg, [g2 "a"])
  , (Bls12_381_G2_scalarMul, [int 3, g2 "a"])
  , (Bls12_381_G2_equal, [g2 "a", g2 "b"])
  , (Bls12_381_G2_compress, [g2 "a"])
  , (Bls12_381_G2_uncompress, [bs (BC.pack "x")])
  , (Bls12_381_G2_hashToGroup, [bs (BC.pack "m"), bs (BC.pack "d")])
  , (Bls12_381_G2_multiScalarMul, [ints [1, 2], g2s ["a", "b"]])
  , (Bls12_381_millerLoop, [g1 "a", g2 "b"])
  , (Bls12_381_mulMlResult, [ml "a", ml "b"])
  , (Bls12_381_finalVerify, [ml "a", ml "b"])
  ]

withoutOperations :: TestTree
withoutOperations =
  testGroup
    "Without operations"
    [ testCase "every builtin is not supported when it saturates" $
        mapM_ (\(f, as) -> evaluate (call f as) @?= Left (NotSupported (call f as))) saturated
    , testCase "a partial application is a value" $
        mapM_ (\(f, as) -> evaluate (call f (init as)) @?= Right (call f (init as))) saturated
    , testCase "a wrong type still fails as it would with operations" $
        evaluate (call Bls12_381_G1_add [g1 "a", g2 "b"]) @?= mismatch (call Bls12_381_G1_add [g1 "a", g2 "b"])
    , testCase "so does a rule of the core" $ do
        let t = call Bls12_381_G1_hashToGroup [bytes 0, bytes 256]
        evaluate t @?= failure t
    ]

answers :: TestTree
answers =
  testGroup
    "With operations"
    [ testCase "G1 add, neg and scalarMul take their arguments in order" $ do
        run (call Bls12_381_G1_add [g1 "a", g1 "b"]) @?= Right (g1 "add a b")
        run (call Bls12_381_G1_neg [g1 "a"]) @?= Right (g1 "neg a")
        run (call Bls12_381_G1_scalarMul [int (-3), g1 "a"]) @?= Right (g1 "mul -3 a")
    , testCase "G2 add, neg and scalarMul" $ do
        run (call Bls12_381_G2_add [g2 "a", g2 "b"]) @?= Right (g2 "add a b")
        run (call Bls12_381_G2_neg [g2 "a"]) @?= Right (g2 "neg a")
        run (call Bls12_381_G2_scalarMul [int 3, g2 "a"]) @?= Right (g2 "mul 3 a")
    , testCase "equal and compress" $ do
        run (call Bls12_381_G1_equal [g1 "a", g1 "a"]) @?= Right (Constant () (CBool True))
        run (call Bls12_381_G1_equal [g1 "a", g1 "b"]) @?= Right (Constant () (CBool False))
        run (call Bls12_381_G2_equal [g2 "a", g2 "a"]) @?= Right (Constant () (CBool True))
        run (call Bls12_381_G1_compress [g1 "a"]) @?= Right (bs (BC.pack "compress a"))
        run (call Bls12_381_G2_compress [g2 "a"]) @?= Right (bs (BC.pack "compress a"))
    , testCase "uncompress, and the bytes that are no point" $ do
        run (call Bls12_381_G1_uncompress [bs (BC.pack "x")]) @?= Right (g1 "uncompress x")
        run (call Bls12_381_G2_uncompress [bs (BC.pack "x")]) @?= Right (g2 "uncompress x")
        let t = call Bls12_381_G1_uncompress [bs (BC.pack "bad")]
            u = call Bls12_381_G2_uncompress [bs (BC.pack "bad")]
        run t @?= failure t
        run u @?= failure u
    , testCase "hashToGroup takes the message first" $ do
        run (call Bls12_381_G1_hashToGroup [bs (BC.pack "m"), bs (BC.pack "d")]) @?= Right (g1 "hash m d")
        run (call Bls12_381_G2_hashToGroup [bs (BC.pack "m"), bs (BC.pack "d")]) @?= Right (g2 "hash m d")
    , testCase "multiScalarMul takes the scalars first, and pairs them with the points" $ do
        run (call Bls12_381_G1_multiScalarMul [ints [1, 2], g1s ["a", "b"]]) @?= Right (g1 "msm [1,2] a,b")
        run (call Bls12_381_G2_multiScalarMul [ints [1], g2s ["a"]]) @?= Right (g2 "msm [1] a")
    , testCase "millerLoop takes the G1 point first" $
        run (call Bls12_381_millerLoop [g1 "a", g2 "b"]) @?= Right (ml "miller a b")
    , testCase "mulMlResult and finalVerify" $ do
        run (call Bls12_381_mulMlResult [ml "a", ml "b"]) @?= Right (ml "mulMl a b")
        run (call Bls12_381_finalVerify [ml "a", ml "a"]) @?= Right (Constant () (CBool True))
        run (call Bls12_381_finalVerify [ml "a", ml "b"]) @?= Right (Constant () (CBool False))
    , testCase "the same answers in every variant" $
        mapM_
          (\v -> under v recording (call Bls12_381_G1_add [g1 "a", g1 "b"]) @?= Right (g1 "add a b"))
          allVariants
    ]
  where
    run = under VariantE recording

-- A failure that is the argument's type, however the library would answer.
structural :: TestTree
structural =
  testGroup
    "Types"
    [ testCase "an argument of another type is refused" $
        mapM_
          (\t -> run t @?= mismatch t)
          [ call Bls12_381_G1_add [g1 "a", g2 "b"]
          , call Bls12_381_G1_add [g2 "a", g1 "b"]
          , call Bls12_381_G1_scalarMul [bs BS.empty, g1 "a"]
          , call Bls12_381_G1_scalarMul [int 1, g2 "a"]
          , call Bls12_381_G1_compress [g2 "a"]
          , call Bls12_381_G1_uncompress [int 1]
          , call Bls12_381_G1_hashToGroup [bs BS.empty, int 1]
          , call Bls12_381_millerLoop [g2 "a", g1 "b"]
          , call Bls12_381_mulMlResult [g1 "a", ml "b"]
          , call Bls12_381_finalVerify [ml "a", g1 "b"]
          ]
    , testCase "a list of the wrong element type is refused even when empty" $
        mapM_
          (\t -> run t @?= mismatch t)
          [ call Bls12_381_G1_multiScalarMul [ints [], ints []]
          , call Bls12_381_G1_multiScalarMul [ints [], g2s []]
          , call Bls12_381_G1_multiScalarMul [g1s [], g1s []]
          , call Bls12_381_G2_multiScalarMul [ints [], g1s []]
          , call Bls12_381_G2_multiScalarMul [ints [1], list TyBool []]
          ]
    , testCase "an element that is not of the list's declared type is refused" $ do
        let wrong = Constant () (CList TyBLS12_381_G1_Element [CInteger 1])
            scalars = Constant () (CList TyInteger [CBool True])
        run (call Bls12_381_G1_multiScalarMul [ints [1], wrong]) @?= mismatch (call Bls12_381_G1_multiScalarMul [ints [1], wrong])
        run (call Bls12_381_G1_multiScalarMul [scalars, g1s []]) @?= mismatch (call Bls12_381_G1_multiScalarMul [scalars, g1s []])
    , testCase "both arguments of a scalar multiplication are read before the scalar is bounded" $ do
        let t = call Bls12_381_G1_scalarMul [int top, g2 "a"]
            u = call Bls12_381_G2_scalarMul [int top, g1 "a"]
        run t @?= mismatch t
        run u @?= mismatch u
    , testCase "both lists of a multi-scalar multiplication are read before the scalars are bounded" $ do
        let t = call Bls12_381_G1_multiScalarMul [ints [top], ints []]
            u = call Bls12_381_G2_multiScalarMul [ints [top], g1s []]
        run t @?= mismatch t
        run u @?= mismatch u
    , testCase "the first argument that fails decides" $ do
        -- The message is too long, and the tag is not even a bytestring.
        let t = call Bls12_381_G1_hashToGroup [bytes 65537, int 1]
        run t @?= failure t
        let u = call Bls12_381_G1_hashToGroup [int 1, bytes 256]
        run u @?= mismatch u
    , testCase "a builtin the machine does not run yet stays unsupported with operations" $ do
        let t = Apply () (Force () (Builtin () HeadList)) (g1s ["a"])
        run t @?= Left (NotSupported t)
    ]
  where
    run = under VariantE neverAsked

-- The tag limit is 255 bytes in every variant.
dstLimit :: TestTree
dstLimit =
  testGroup
    "Domain separation tag"
    [ testCase "255 bytes is passed to the library" $
        mapM_
          (\v -> under v recording (call Bls12_381_G1_hashToGroup [bs BS.empty, bytes 255]) @?= Right (g1 ("hash  " <> replicate 255 '\a')))
          allVariants
    , testCase "256 bytes fails without asking, in every variant" $
        mapM_
          ( \v -> do
              let t = call Bls12_381_G1_hashToGroup [bs BS.empty, bytes 256]
                  u = call Bls12_381_G2_hashToGroup [bs BS.empty, bytes 256]
              under v neverAsked t @?= failure t
              under v neverAsked u @?= failure u
          )
          allVariants
    ]

-- The message limit is 65,536 bytes, in D and E.
messageLimit :: TestTree
messageLimit =
  testGroup
    "Message"
    [ testCase "65536 bytes is passed to the library in every variant" $
        mapM_
          (\v -> under v recording (call Bls12_381_G2_hashToGroup [bytes 65536, bs BS.empty]) @?= Right (g2 ("hash " <> replicate 65536 '\a' <> " ")))
          allVariants
    , testCase "65537 bytes fails in D and E" $
        mapM_
          ( \v -> do
              let t = call Bls12_381_G1_hashToGroup [bytes 65537, bs BS.empty]
                  u = call Bls12_381_G2_hashToGroup [bytes 65537, bs BS.empty]
              under v neverAsked t @?= failure t
              under v neverAsked u @?= failure u
          )
          [VariantD, VariantE]
    , testCase "and is passed on in A, B and C" $
        mapM_
          (\v -> under v recording (call Bls12_381_G1_hashToGroup [bytes 65537, bs BS.empty]) @?= Right (g1 ("hash " <> replicate 65537 '\a' <> " ")))
          [VariantA, VariantB, VariantC]
    , testCase "so there a tag of the wrong type is what fails" $
        mapM_
          ( \v -> do
              let t = call Bls12_381_G1_hashToGroup [bytes 65537, int 1]
              under v neverAsked t @?= mismatch t
          )
          [VariantA, VariantB, VariantC]
    ]

top :: Integer
top = 2 ^ (4095 :: Int)

-- scalarMul takes 4,096 signed bits in D and E, and any integer before.
scalarMulBound :: TestTree
scalarMulBound =
  testGroup
    "scalarMul scalar"
    [ testCase "the edges of the range are passed on in every variant" $
        mapM_
          ( \v -> mapM_
              ( \n -> do
                  under v recording (call Bls12_381_G1_scalarMul [int n, g1 "a"]) @?= Right (g1 ("mul " <> show n <> " a"))
                  under v recording (call Bls12_381_G2_scalarMul [int n, g2 "a"]) @?= Right (g2 ("mul " <> show n <> " a"))
              )
              [top - 1, negate top]
          )
          allVariants
    , testCase "one past either edge fails in D and E" $
        mapM_
          ( \v -> mapM_
              ( \n -> do
                  let t = call Bls12_381_G1_scalarMul [int n, g1 "a"]
                      u = call Bls12_381_G2_scalarMul [int n, g2 "a"]
                  under v neverAsked t @?= failure t
                  under v neverAsked u @?= failure u
              )
              [top, negate top - 1, 2 ^ (8192 :: Int) + 5]
          )
          [VariantD, VariantE]
    , testCase "and is passed on in A, B and C" $
        mapM_
          ( \v -> do
              under v recording (call Bls12_381_G1_scalarMul [int top, g1 "a"]) @?= Right (g1 ("mul " <> show top <> " a"))
              under v recording (call Bls12_381_G2_scalarMul [int top, g2 "a"]) @?= Right (g2 ("mul " <> show top <> " a"))
          )
          [VariantA, VariantB, VariantC]
    ]

-- multiScalarMul bounds every scalar of the first list in every variant.
multiScalarMulBound :: TestTree
multiScalarMulBound =
  testGroup
    "multiScalarMul scalars"
    [ testCase "the edges are passed on" $
        mapM_
          ( \v -> do
              under v recording (call Bls12_381_G1_multiScalarMul [ints [top - 1, negate top], g1s ["a", "b"]]) @?= Right (g1 ("msm " <> show [top - 1, negate top] <> " a,b"))
              under v recording (call Bls12_381_G2_multiScalarMul [ints [top - 1, negate top], g2s ["a", "b"]]) @?= Right (g2 ("msm " <> show [top - 1, negate top] <> " a,b"))
          )
          allVariants
    , testCase "a scalar past either edge fails in every variant" $
        mapM_
          ( \v -> mapM_
              (\n -> let t = call Bls12_381_G1_multiScalarMul [ints [1, n], g1s ["a", "b"]] in under v neverAsked t @?= failure t)
              [top, negate top - 1]
          )
          allVariants
    , testCase "also beyond the end of the shorter list" $
        mapM_
          (\v -> let t = call Bls12_381_G2_multiScalarMul [ints [1, top], g2s ["a"]] in under v neverAsked t @?= failure t)
          allVariants
    , testCase "also with no points" $
        mapM_
          (\v -> let t = call Bls12_381_G1_multiScalarMul [ints [top], g1s []] in under v neverAsked t @?= failure t)
          allVariants
    ]

-- The library sees the pairs, so the longer list loses its tail, as in
-- plutus-core.
pairsTruncate :: TestTree
pairsTruncate =
  testCase "lists of different lengths are cut to the shorter" $ do
    under VariantE recording (call Bls12_381_G1_multiScalarMul [ints [], g1s []]) @?= Right (g1 "msm [] ")
    under VariantE recording (call Bls12_381_G1_multiScalarMul [ints [1], g1s []]) @?= Right (g1 "msm [] ")
    under VariantE recording (call Bls12_381_G1_multiScalarMul [ints [], g1s ["a"]]) @?= Right (g1 "msm [] ")
    under VariantE recording (call Bls12_381_G1_multiScalarMul [ints [1, 2, 3], g1s ["a", "b"]]) @?= Right (g1 "msm [1,2] a,b")
    under VariantE recording (call Bls12_381_G2_multiScalarMul [ints [1], g2s ["a", "b", "c"]]) @?= Right (g2 "msm [1] a")

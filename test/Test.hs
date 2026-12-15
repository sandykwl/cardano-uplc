{- The test suite. The flat codec's tests are here. The other groups, from Data
as CBOR to the conformance cases, are in the modules that main lists.

Round trips check that the encoder and decoder agree with each other. The
golden test checks that they agree with the reference, on a small program
whose bytes plutus-core reads and writes back unchanged. The negative cases
are copied byte for byte from amaru-uplc's conformance suite, and each checks
the exact error and where it happened, not just that decoding failed. The
last group covers types without values, and data constants.
-}
module Main (main) where

import Control.Exception (ErrorCall (ErrorCall), evaluate, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (digitToInt)
import Data.Foldable (toList)
import Data.Text qualified as T
import Data.Vector qualified as Vector
import Data.Vector.Strict qualified as Strict
import Test.Tasty (TestTree, adjustOption, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (QuickCheckTests, testProperty, (===))
import Cardano.UPLC.Bls.Internal (G1Element (..), G2Element (..), MlResult (..))
import Cardano.UPLC.Builtin (DefaultFun (..))
import Cardano.UPLC.Constant (Constant (..))
import Cardano.UPLC.Data qualified as Data
import Cardano.UPLC.Data.Cbor (DataDecodeError (..))
import Cardano.UPLC.Flat (
  DecodeError (..),
  decodeProgram,
  encodeProgram,
 )
import Cardano.UPLC.Name (DeBruijn (DeBruijn), Name (Name), Unique (Unique))
import Cardano.UPLC.Term (Program (Program), Term (..), Version (Version))
import Cardano.UPLC.Test.Gen (Encodable (Encodable), Nested (Nested))
import Cardano.UPLC.Ty (Ty (..))
import Builtins.Bitwise (bitwiseTests)
import Builtins.Bls (blsTests)
import Builtins.ByteString (byteStringTests)
import Builtins.Hash (hashTests)
import Builtins.Integer (integerTests)
import Builtins.Signature (signatureTests)
import Conformance (conformanceTests)
import DataCbor (dataCborTests)
import Machine (machineTests)
import ValueFlat (valueFlatTests)

main :: IO ()
main = do
  conformance <- conformanceTests
  defaultMain . adjustOption (max (1_000 :: QuickCheckTests)) $
    testGroup
      "cardano-uplc"
      [ testGroup "Flat" [tagTables, roundTrips, annotations, golden, goldenShapes, goldenChunks, goldenSpec, negatives, padding, readingRules, gaps, blsValues]
      , dataCborTests
      , valueFlatTests
      , machineTests
      , names
      , integerTests
      , byteStringTests
      , hashTests
      , signatureTests
      , bitwiseTests
      , blsTests
      , conformance
      ]

-- Position in the declaration is the wire tag, so a dropped or reordered
-- line would renumber everything after it and no round trip would notice.
-- The builtin tags are ones the conformance corpus pins by its bytes; the
-- term tags come from the specification's table.
tagTables :: TestTree
tagTables =
  testGroup
    "Tag tables"
    [ testCase "the builtin table ends at tag 93" $
        fromEnum (maxBound :: DefaultFun) @?= 93
    , testCase "builtin tags match the corpus" $
        map fromEnum [Sha2_256, SerialiseData, Bls12_381_G1_uncompress, Bls12_381_G1_hashToGroup, Keccak_256, IndexArray]
          @?= [18, 51, 59, 60, 71, 91]
    ]

names :: TestTree
names =
  testGroup
    "Names"
    [ testCase "names with the same unique are equal, whatever their text" $
        Name (T.pack "x") (Unique 1) == Name (T.pack "y") (Unique 1) @?= True
    , testCase "names with different uniques are not" $
        Name (T.pack "x") (Unique 1) == Name (T.pack "x") (Unique 2) @?= False
    ]

roundTrips :: TestTree
roundTrips =
  testGroup
    "Round trips"
    [ testProperty "programs" $
        \(Encodable p) -> roundTrip p
    , testProperty "constants at nested types" $
        \(Nested c) -> roundTrip (Program () (Version 1 1 0) (Constant () c))
    ]
  where
    roundTrip p = decodeProgram (encodeProgram p) === Right p

annotations :: TestTree
annotations =
  testGroup
    "Annotations"
    [ testProperty "the encoder ignores them" $
        \(Encodable p) -> encodeProgram (fmap (const (7 :: Int)) p) === encodeProgram p
    , -- The derived instances reach the last parameter, so a fold collects
      -- annotations and never the binder.
      testCase "a fold collects annotations, not binders" $
        toList (LamAbs 'a' (DeBruijn 0) (Var 'b' (DeBruijn 1))) @?= "ab"
    ]

{- (program 1.1.0
     [ [ (lam x (lam y [ [ (builtin addInteger) x ] y ])) (con integer 2) ]
       (con integer 3) ])

   Its fifteen bytes were worked out by hand from the specification, and
   plutus-core decodes and re-encodes them unchanged. -}
golden :: TestTree
golden =
  testGroup
    "Golden"
    [ testCase "the worked example encodes to the reference bytes" $
        encodeProgram example @?= exampleBytes
    , testCase "the reference bytes decode to the worked example" $
        decodeProgram exampleBytes @?= Right example
    ]
  where
    example =
      Program () (Version 1 1 0) $
        Apply ()
          ( Apply ()
              ( LamAbs () (DeBruijn 0) . LamAbs () (DeBruijn 0) $
                  Apply () (Apply () (Builtin () AddInteger) (Var () (DeBruijn 2))) (Var () (DeBruijn 1))
              )
              (Constant () (CInteger 2))
          )
          (Constant () (CInteger 3))
    exampleBytes =
      BS.pack [0x01, 0x01, 0x00, 0x33, 0x22, 0x33, 0x70, 0x00, 0x04, 0x00, 0x29, 0x00, 0x22, 0x40, 0x0d]

{- (program 1.1.0
     (case (constr 1 (delay (force (error))) (con bool True))
           (con unit ())
           (con (list (pair bytestring string)) [(#ab, "a")])))

   Worked out by hand from the specification's rules, to cover the term
   and constant shapes the worked example leaves out: delay, force, error,
   constr, case, bool, unit, bytestring, string, list and pair. -}
goldenShapes :: TestTree
goldenShapes =
  testGroup
    "Golden, the other shapes"
    [ testCase "encodes to the hand-computed bytes" $
        encodeProgram shapes @?= shapesBytes
    , testCase "the hand-computed bytes decode to it" $
        decodeProgram shapesBytes @?= Right shapes
    ]
  where
    shapes =
      Program () (Version 1 1 0) $
        Case ()
          (Constr () 1 [Delay () (Force () (Error ())), Constant () (CBool True)])
          ( Vector.fromList
            [ Constant () CUnit
            , Constant ()
                ( CList
                    (TyPair TyByteString TyString)
                    [CPair TyByteString TyString (CByteString (BS.pack [0xab])) (CString (T.pack "a"))]
                )
            ]
          )
    shapesBytes =
      BS.pack
        [ 0x01, 0x01, 0x00 -- version
        , 0x98 -- case, constr
        , 0x01 -- constr tag 1
        , 0x8a, 0xb5, 0x28, 0xa9, 0x35 -- fields: delay force error, bool true; branch 1: unit; branch 2 begins
        , 0x2f, 0x5b, 0xde, 0xd1, 0x93 -- type tags [7,5,7,7,6,1,2]; list cons; padding
        , 0x01, 0xab, 0x00 -- bytestring #ab
        , 0x01, 0x01, 0x61, 0x00 -- padding, string "a"
        , 0x01 -- list end, branches end, final padding
        ]

-- A 300-byte string: the writer must split it 255 then 45, because that is
-- the split the reference writes and the script hash depends on it. The
-- generators never reach 255 bytes, so this is pinned by hand.
goldenChunks :: TestTree
goldenChunks =
  testGroup
    "Golden, chunking"
    [ testCase "a 300-byte string is written as 255 and 45" $
        encodeProgram program @?= bytes
    , testCase "and reads back" $
        decodeProgram bytes @?= Right program
    ]
  where
    program = Program () (Version 1 1 0) (Constant () (CByteString (BS.replicate 300 0xab)))
    bytes =
      BS.concat
        [ BS.pack [0x01, 0x01, 0x00, 0x48, 0x81] -- version; constant, type [1], padding
        , BS.pack [0xff], BS.replicate 255 0xab
        , BS.pack [0x2d], BS.replicate 45 0xab
        , BS.pack [0x00, 0x01] -- end of chunks, final padding
        ]

{- (program 5.0.2
     [ [ (builtin indexByteString) (con bytestring #1a5f783625ee8c) ]
       (con integer 54321) ])

   The specification's own worked example, Appendix C.5, with the bytes it
   prints. Version 5.0.2 is not one the ledger accepts, but the format reads
   any version. -}
goldenSpec :: TestTree
goldenSpec =
  testGroup
    "Golden, the specification's example"
    [ testCase "encodes to the bytes the specification prints" $
        encodeProgram program @?= bytes
    , testCase "and those bytes decode to it" $
        decodeProgram bytes @?= Right program
    ]
  where
    program =
      Program () (Version 5 0 2) $
        Apply ()
          (Apply () (Builtin () IndexByteString) (Constant () (CByteString (BS.pack [0x1a, 0x5f, 0x78, 0x36, 0x25, 0xee, 0x8c]))))
          (Constant () (CInteger 54321))
    bytes =
      BS.pack
        [ 0x05, 0x00, 0x02, 0x33, 0x71, 0xc9, 0x11, 0x07, 0x1a, 0x5f, 0x78, 0x36, 0x25, 0xee
        , 0x8c, 0x00, 0x48, 0x38, 0xb4, 0x01, 0x81
        ]

-- amaru-uplc's negative conformance cases, byte for byte.
negatives :: TestTree
negatives =
  testGroup
    "Conformance negatives"
    [ -- bls/g1-element: the type tag [9] decodes, the value doesn't. Flat has
      -- no encoding for a BLS point, and the reference refuses it too.
      testCase "a BLS G1 value is refused" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x4c, 0x81, 0x00])
          @?= Left (UnsupportedValue TyBLS12_381_G1_Element 34)
    , testCase "case below 1.1.0 is refused" $
        decodeProgram (BS.pack [0x01, 0x00, 0x00, 0x96, 0x01])
          @?= Left (TermNotInVersion 9 24)
    , testCase "constr below 1.1.0 is refused" $
        decodeProgram (BS.pack [0x01, 0x00, 0x00, 0x80, 0x01])
          @?= Left (TermNotInVersion 8 24)
    , -- constr/tag-overflow: a tag of exactly 2^64. Truncated, it would
      -- have decoded as tag 0.
      testCase "a constr tag of 2^64 overflows" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x88, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x00, 0x21])
          @?= Left (WordOverflow 28)
    , -- var/free: index 1 with no enclosing lambda decodes, because scope
      -- checking is a later pass. Upstream's conformance runner refuses it
      -- when it turns the program back into names, and expects a decode
      -- error.
      testCase "a free variable decodes" $
        decodeProgram (BS.pack [0x01, 0x00, 0x00, 0x00, 0x11])
          @?= Right (Program () (Version 1 0 0) (Var () (DeBruijn 1)))
    ]

-- Both references read padding as 0s up to the first 1 and then require
-- byte alignment, so extra zero bytes pass and a 1 mid-byte does not.
padding :: TestTree
padding =
  testGroup
    "Padding"
    [ testCase "whole extra bytes of 0s are accepted" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x60, 0x00, 0x01])
          @?= Right (Program () (Version 1 1 0) (Error ()))
    , testCase "a closing 1 that does not end a byte is refused" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x62])
          @?= Left (BadFiller 28)
    ]

-- How numbers written with extra zero groups are read, matched to
-- plutus-core's decoders at 1.70.0.0. Indices and constr tags take at most ten
-- groups, as plutus-core's Word64 reader does. Versions and integer
-- constants are unbounded naturals there, so any padding is accepted.
readingRules :: TestTree
readingRules =
  testGroup
    "Reading rules"
    [ testCase "an index padded to two groups is read" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x08, 0x10, 0x01])
          @?= Right (Program () (Version 1 1 0) (Var () (DeBruijn 1)))
    , testCase "an index padded to ten groups is read" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x08, 0x18, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x00, 0x01])
          @?= Right (Program () (Version 1 1 0) (Var () (DeBruijn 1)))
    , testCase "an index padded to eleven groups is refused" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x08, 0x18, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x00, 0x01])
          @?= Left (WordOverflow 28)
    , testCase "a constr tag padded to two groups is read" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x88, 0x10, 0x01])
          @?= Right (Program () (Version 1 1 0) (Constr () 1 []))
    , testCase "a constr tag padded to eleven groups is refused" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x88, 0x18, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x00, 0x01])
          @?= Left (WordOverflow 28)
    , testCase "a version padded to eleven groups is read" $
        decodeProgram (BS.pack [0x81, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x00, 0x01, 0x00, 0x61])
          @?= Right (Program () (Version 1 1 0) (Error ()))
    , -- Flat allows any version. The ledger refuses this one later, as it
      -- refuses every version but 1.0.0 and 1.1.0.
      testCase "a version past 2^64 is read" $
        decodeProgram (BS.pack [0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x02, 0x01, 0x00, 0x61])
          @?= Right (Program () (Version (2 ^ (64 :: Int)) 1 0) (Error ()))
    , -- "abc" split 1 + 2: the reader takes any chunking, as the
      -- reference's does; only the writer is held to 255-byte chunks.
      testCase "a non-canonically chunked byte string is read" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x48, 0x81, 0x01, 0x61, 0x02, 0x62, 0x63, 0x00, 0x01])
          @?= Right (Program () (Version 1 1 0) (Constant () (CByteString (BS.pack [0x61, 0x62, 0x63]))))
    , testCase "a string that is not UTF-8 is refused" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x49, 0x01, 0x01, 0xff, 0x00, 0x01])
          @?= Left (InvalidUtf8 34)
    , testCase "a byte after the final padding is refused" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x61, 0x00])
          @?= Left (TrailingInput 32)
    , -- Index zero points at no binder; like the reference, the decoder
      -- leaves that to scope checking.
      testCase "index zero is read" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x00, 0x01])
          @?= Right (Program () (Version 1 1 0) (Var () (DeBruijn 0)))
    , testCase "a padded integer constant is read" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x48, 0x21, 0x20, 0x20, 0x00, 0x01])
          @?= Right (Program () (Version 1 1 0) (Constant () (CInteger 2)))
    ]

-- A BLS type with no value works. A data constant is its CBOR in a byte
-- string; the bytes here are ones plutus-core reads and writes the same way.
gaps :: TestTree
gaps =
  testGroup
    "Types without values, and data"
    [ testCase "an empty list of BLS elements round-trips" $ do
        let p = Program () (Version 1 1 0) (Constant () (CList TyBLS12_381_G1_Element []))
        decodeProgram (encodeProgram p) @?= Right p
    , testCase "a data constant is written as its CBOR" $
        encodeProgram dataI0 @?= dataI0Bytes
    , testCase "and read back" $
        decodeProgram dataI0Bytes @?= Right dataI0
    , -- The reference reads one value and ignores the rest of the byte string.
      testCase "bytes after the value are ignored, as the reference ignores them" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x4c, 0x01, 0x02, 0x00, 0x00, 0x00, 0x01])
          @?= Right dataI0
    , testCase "a data constant with no bytes is refused" $
        decodeProgram (BS.pack [0x01, 0x01, 0x00, 0x4c, 0x01, 0x00, 0x01])
          @?= Left (InvalidData 34 (CborError 0 (T.pack "end of input")))
    ]
  where
    dataI0 = Program () (Version 1 1 0) (Constant () (CData (Data.I 0)))
    dataI0Bytes = BS.pack [0x01, 0x01, 0x00, 0x4c, 0x01, 0x01, 0x00, 0x00, 0x01]

-- Flat has no form for a BLS12-381 value, and plutus-core raises when asked
-- to write one. The type alone is fine. The two empty lists stand with the
-- same bits in plutus-core's multiScalarMul conformance cases; the empty
-- array is worked out from the format and has not been run through
-- plutus-core.
blsValues :: TestTree
blsValues =
  testGroup
    "BLS12-381 values"
    [ testGroup
        "empty containers encode"
        [ emptyContainer "list of G1 elements" "0101004bd721" (CList TyBLS12_381_G1_Element [])
        , emptyContainer "list of G2 elements" "0101004bd741" (CList TyBLS12_381_G2_Element [])
        , emptyContainer "array of MlResults" "0101004bf361" (CArray TyBLS12_381_MlResult (Strict.fromList []))
        ]
    , testGroup
        "a value is refused"
        [ refused "a G1 element" g1Message (CBLS12_381_G1_Element (G1Element (BS.replicate 48 1)))
        , refused "a G2 element" g2Message (CBLS12_381_G2_Element (G2Element (BS.replicate 96 1)))
        , refused "an MlResult" mlMessage (CBLS12_381_MlResult (MlResult (BS.replicate 576 1)))
        , refused "a G1 element in a list" g1Message (CList TyBLS12_381_G1_Element [CBLS12_381_G1_Element (G1Element (BS.replicate 48 1))])
        , refused "a G2 element in a pair" g2Message (CPair TyBLS12_381_G2_Element TyInteger (CBLS12_381_G2_Element (G2Element (BS.replicate 96 1))) (CInteger 1))
        , refused "a G1 element in an array" g1Message (CArray TyBLS12_381_G1_Element (Strict.fromList [CBLS12_381_G1_Element (G1Element (BS.replicate 48 1))]))
        , refused "an MlResult as the second of a pair" mlMessage (CPair TyInteger TyBLS12_381_MlResult (CInteger 1) (CBLS12_381_MlResult (MlResult (BS.replicate 576 1))))
        ]
    , testGroup
        "the decoder refuses a value"
        [ decodeRefused "a G2 element" "0100 1 1010 0" TyBLS12_381_G2_Element 34
        , decodeRefused "an MlResult" "0100 1 1011 0" TyBLS12_381_MlResult 34
        , -- 24 bits of version, 4 of term tag, 16 of type, then the bit that
          -- says an element follows.
          decodeRefused "an element of a list" "0100 1 0111 1 0101 1 1001 0 1" TyBLS12_381_G1_Element 45
        , decodeRefused "the first of a pair" "0100 1 0111 1 0111 1 0110 1 1001 1 0000 0" TyBLS12_381_G1_Element 54
        , decodeRefused "an element of an array" "0100 1 0111 1 1100 1 1001 0 1" TyBLS12_381_G1_Element 45
        , -- The integer 0 takes eight bits before the element.
          decodeRefused "the second of a pair" "0100 1 0111 1 0111 1 0110 1 0000 1 1001 0 00000000" TyBLS12_381_G1_Element 62
        ]
    , testCase "a point prints as its hex, an MlResult as opaque" $ do
        show (G1Element (BS.pack [0x00, 0xab])) @?= "0x00ab"
        show (G2Element (BS.pack [0xc0, 0x0f])) @?= "0xc00f"
        show (MlResult (BS.replicate 576 1)) @?= "<opaque>"
    ]
  where
    version = "00000001 00000001 00000000 "
    g1Message = "Flat encoding is not supported for objects of type bls12_381_G1_element: use bls12_381_G1_compress to obtain a bytestring instead."
    g2Message = "Flat encoding is not supported for objects of type bls12_381_G2_element: use bls12_381_G2_compress to obtain a bytestring instead."
    mlMessage = "Flat encoding is not supported for objects of type bls12_381_mlresult"

    emptyContainer name hex c =
      testCase name $ do
        let p = Program () (Version 1 1 0) (Constant () c)
        encodeProgram p @?= unhex hex
        decodeProgram (unhex hex) @?= Right p

    -- The error is raised only when the bytes are demanded, so the test
    -- forces their length.
    refused name message c =
      testCase name $ do
        r <- try (evaluate (BS.length (encodeProgram (Program () (Version 1 1 0) (Constant () c)))))
        -- The pattern leaves out the call stack the exception also carries.
        either (\(ErrorCall m) -> m) show r @?= message

    decodeRefused name bits ty offset =
      testCase name $
        decodeProgram (fromBits (version <> bits)) @?= Left (UnsupportedValue ty offset)

unhex :: String -> ByteString
unhex = BS.pack . go
  where
    go (a : b : rest) = fromIntegral (digitToInt a * 16 + digitToInt b) : go rest
    go _ = []

-- Bits written out, spaces ignored, then flat's padding: zeros and a 1 to the
-- end of the byte.
fromBits :: String -> ByteString
fromBits s = BS.pack (bytes (bits <> replicate pad '0' <> "1"))
  where
    bits = filter (`elem` "01") s
    pad = (7 - length bits) `mod` 8
    bytes [] = []
    bytes xs = foldl (\acc b -> acc * 2 + (if b == '1' then 1 else 0)) 0 (take 8 xs) : bytes (drop 8 xs)

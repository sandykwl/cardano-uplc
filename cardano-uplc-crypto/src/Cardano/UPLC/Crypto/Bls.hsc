{-# LANGUAGE CApiFFI #-}

#include <blst.h>

{- | The BLS12-381 operations of Plutus Core, on blst.

Each operation calls the blst functions that @cardano-crypto-class@ 2.6.0.0
calls, with the same sizes. plutus-core reaches blst through that package, so
the results are the chain's.

A point is held as its compressed bytes. Every held point came from
@uncompress@, which checks it, from @hashToGroup@, or from an operation on
such points, so it is in the group. It is uncompressed again without the
subgroup test, and compressing it gives back the bytes it holds.

Each operation uncompresses its arguments into fresh memory, calls blst, and
compresses the result. The buffers are made here, with the alignment of
blst's structures, and nothing blst writes is shared between calls. That is
why 'unsafeDupablePerformIO' is safe here.

@since 0.1.0
-}
module Cardano.UPLC.Crypto.Bls (
  libraryBls,
) where

import Control.Monad (forM_, unless)
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe qualified as BU
import Data.Word (Word8)
import Foreign.C.Types (CBool (..), CInt (..), CSize (..))
import Foreign.Marshal.Alloc (allocaBytesAligned)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (pokeElemOff, sizeOf)
import System.IO.Unsafe (unsafeDupablePerformIO)
import Cardano.UPLC.Bls.Internal (G1Element (..), G2Element (..), MlResult (..))
import Cardano.UPLC.Machine (BlsOperations (..))

{- | The nineteen operations, to put in the @blsOperations@ field of @Params@,
as @libraryParams@ does. A @Params@ that leaves the field @Nothing@ compiles,
and the BLS12-381 builtins then answer @NotSupported@ when they run.

@since 0.1.0
-}
libraryBls :: BlsOperations
libraryBls =
  BlsOperations
    { g1Add = \(G1Element a) (G1Element b) -> G1Element (addPoints g1 a b)
    , g1Neg = \(G1Element a) -> G1Element (negPoint g1 a)
    , g1ScalarMul = \n (G1Element a) -> G1Element (scalarMul g1 n a)
    , g1Equal = \(G1Element a) (G1Element b) -> equalPoints g1 a b
    , g1Compress = \(G1Element a) -> a
    , g1Uncompress = fmap G1Element . uncompressPoint g1
    , g1HashToGroup = \msg dst -> G1Element (hashToGroup g1 msg dst)
    , g1MultiScalarMul = \pairs -> G1Element (multiScalarMul g1 [(n, a) | (n, G1Element a) <- pairs])
    , g2Add = \(G2Element a) (G2Element b) -> G2Element (addPoints g2 a b)
    , g2Neg = \(G2Element a) -> G2Element (negPoint g2 a)
    , g2ScalarMul = \n (G2Element a) -> G2Element (scalarMul g2 n a)
    , g2Equal = \(G2Element a) (G2Element b) -> equalPoints g2 a b
    , g2Compress = \(G2Element a) -> a
    , g2Uncompress = fmap G2Element . uncompressPoint g2
    , g2HashToGroup = \msg dst -> G2Element (hashToGroup g2 msg dst)
    , g2MultiScalarMul = \pairs -> G2Element (multiScalarMul g2 [(n, a) | (n, G2Element a) <- pairs])
    , millerLoop = \(G1Element a) (G2Element b) -> MlResult (millerLoopBytes a b)
    , mulMlResult = \(MlResult a) (MlResult b) -> MlResult (mulFp12 a b)
    , finalVerify = \(MlResult a) (MlResult b) -> finalVerifyBytes a b
    }

-- The blst structures, which Haskell only ever holds by pointer.
data P1
data A1
data P2
data A2
data Fp12
data Scalar

-- The arrays of pointers are @Ptr ()@ in the imports, because the header
-- types them @const T *const []@ and a C compiler warns about @void **@
-- there, or refuses it.

-- | The blst functions of one group, so that G1 and G2 share their code.
-- @p@ is the group's projective point and @a@ its affine point.
data Curve p a = Curve
  { pointSize :: !Int
  , affineSize :: !Int
  , compressedSize :: !Int
  , cAddOrDouble :: Ptr p -> Ptr p -> Ptr p -> IO ()
  , cCneg :: Ptr p -> CBool -> IO ()
  , cMult :: Ptr p -> Ptr p -> Ptr Scalar -> CSize -> IO ()
  , cIsEqual :: Ptr p -> Ptr p -> IO CBool
  , cCompress :: Ptr Word8 -> Ptr p -> IO ()
  , cUncompress :: Ptr a -> Ptr Word8 -> IO CInt
  , cFromAffine :: Ptr p -> Ptr a -> IO ()
  , cInGroup :: Ptr p -> IO CBool
  , cHashTo :: Ptr p -> Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> IO ()
  , cToAffine :: Ptr a -> Ptr p -> IO ()
  , cIsInf :: Ptr p -> IO CBool
  , cToAffines :: Ptr a -> Ptr () -> CSize -> IO ()
  , cPippenger :: Ptr p -> Ptr () -> CSize -> Ptr () -> CSize -> Ptr () -> IO ()
  , cScratchSize :: CSize -> IO CSize
  }

g1 :: Curve P1 A1
g1 =
  Curve
    { pointSize = #{size blst_p1}
    , affineSize = #{size blst_p1_affine}
    , compressedSize = 48
    , cAddOrDouble = c_g1_add_or_double
    , cCneg = c_g1_cneg
    , cMult = c_g1_mult
    , cIsEqual = c_g1_is_equal
    , cCompress = c_g1_compress
    , cUncompress = c_g1_uncompress
    , cFromAffine = c_g1_from_affine
    , cInGroup = c_g1_in_group
    , cHashTo = c_g1_hash_to
    , cToAffine = c_g1_to_affine
    , cIsInf = c_g1_is_inf
    , cToAffines = c_g1_to_affines
    , cPippenger = c_g1_pippenger
    , cScratchSize = c_g1_scratch_size
    }

g2 :: Curve P2 A2
g2 =
  Curve
    { pointSize = #{size blst_p2}
    , affineSize = #{size blst_p2_affine}
    , compressedSize = 96
    , cAddOrDouble = c_g2_add_or_double
    , cCneg = c_g2_cneg
    , cMult = c_g2_mult
    , cIsEqual = c_g2_is_equal
    , cCompress = c_g2_compress
    , cUncompress = c_g2_uncompress
    , cFromAffine = c_g2_from_affine
    , cInGroup = c_g2_in_group
    , cHashTo = c_g2_hash_to
    , cToAffine = c_g2_to_affine
    , cIsInf = c_g2_is_inf
    , cToAffines = c_g2_to_affines
    , cPippenger = c_g2_pippenger
    , cScratchSize = c_g2_scratch_size
    }

-- Memory -------------------------------------------------------------------

-- blst's structures are made of 64-bit limbs.
limbAlignment :: Int
limbAlignment = #{alignment limb_t}

scalarSize :: Int
scalarSize = #{size blst_scalar}

fp12Size :: Int
fp12Size = #{size blst_fp12}

success :: CInt
success = #{const BLST_SUCCESS}

ptrSize :: Int
ptrSize = sizeOf (nullPtr :: Ptr ())

buffer :: Int -> (Ptr a -> IO b) -> IO b
buffer n = allocaBytesAligned n limbAlignment

-- Group operations ---------------------------------------------------------

-- cardano-crypto-class checks the length before calling blst, because
-- blst_p?_uncompress reads a fixed number of bytes, and then runs the
-- subgroup test. The test is skipped for bytes this module compressed itself.
uncompressInto :: Curve p a -> Bool -> ByteString -> Ptr p -> IO Bool
uncompressInto c checkGroup bytes p
  | BS.length bytes /= compressedSize c = pure False
  | otherwise = buffer (affineSize c) $ \aff ->
      BS.useAsCStringLen bytes $ \(src, _) -> do
        status <- cUncompress c aff (castPtr src)
        if status /= success
          then pure False
          else do
            cFromAffine c p aff
            if checkGroup then (/= 0) <$> cInGroup c p else pure True

-- A point this module compressed, uncompressed into memory of its own.
withPoint :: Curve p a -> ByteString -> (Ptr p -> IO r) -> IO r
withPoint c bytes k = buffer (pointSize c) $ \p -> do
  ok <- uncompressInto c False bytes p
  unless ok $ error "Cardano.UPLC.Crypto.Bls: a held point does not uncompress"
  k p

compressPoint :: Curve p a -> Ptr p -> IO ByteString
compressPoint c p = buffer (compressedSize c) $ \out -> do
  cCompress c out p
  BS.packCStringLen (castPtr out, compressedSize c)

uncompressPoint :: Curve p a -> ByteString -> Maybe ByteString
uncompressPoint c bytes = unsafeDupablePerformIO . buffer (pointSize c) $ \p -> do
  ok <- uncompressInto c True bytes p
  if ok then Just <$> compressPoint c p else pure Nothing

addPoints :: Curve p a -> ByteString -> ByteString -> ByteString
addPoints c a b = unsafeDupablePerformIO $
  withPoint c a $ \pa -> withPoint c b $ \pb -> buffer (pointSize c) $ \out -> do
    cAddOrDouble c out pa pb
    compressPoint c out

-- blst negates in place, and the point here is this call's own copy.
negPoint :: Curve p a -> ByteString -> ByteString
negPoint c a = unsafeDupablePerformIO . withPoint c a $ \p -> do
  cCneg c p 1
  compressPoint c p

equalPoints :: Curve p a -> ByteString -> ByteString -> Bool
equalPoints c a b = unsafeDupablePerformIO $
  withPoint c a $ \pa -> withPoint c b $ \pb -> (/= 0) <$> cIsEqual c pa pb

hashToGroup :: Curve p a -> ByteString -> ByteString -> ByteString
hashToGroup c msg dst = unsafeDupablePerformIO $
  BS.useAsCStringLen msg $ \(m, mlen) ->
    BS.useAsCStringLen dst $ \(d, dlen) -> buffer (pointSize c) $ \out -> do
      cHashTo c out (castPtr m) (fromIntegral mlen) (castPtr d) (fromIntegral dlen) nullPtr 0
      compressPoint c out

-- Scalars ------------------------------------------------------------------

-- The order of the group, which both groups share.
groupOrder :: Integer
groupOrder = 0x73eda753299d7d483339d80809a1d80553bda402fffe5bfeffffffff00000001

-- The scalar reduced modulo the group order, as 32 bytes big-endian, and then
-- turned into blst's little-endian scalar.
scalarInto :: Integer -> Ptr Scalar -> IO ()
scalarInto n out = BS.useAsCStringLen bytes $ \(src, _) -> c_scalar_from_bendian out (castPtr src)
  where
    m = n `mod` groupOrder
    bytes = BS.pack [fromIntegral (m `shiftR` (8 * i)) | i <- [scalarSize - 1, scalarSize - 2 .. 0]]

scalarToInteger :: Ptr Scalar -> IO Integer
scalarToInteger sc = buffer scalarSize $ \raw -> do
  c_bendian_from_scalar raw sc
  BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 <$> BS.packCStringLen (castPtr raw, scalarSize)

-- 256 bits, as blsMult in cardano-crypto-class 2.6.0.0 passes.
scalarMulIO :: Curve p a -> Integer -> ByteString -> IO ByteString
scalarMulIO c n a = withPoint c a $ \p -> buffer scalarSize $ \sc -> buffer (pointSize c) $ \out -> do
  scalarInto n sc
  cMult c out p sc 256
  compressPoint c out

scalarMul :: Curve p a -> Integer -> ByteString -> ByteString
scalarMul c n = unsafeDupablePerformIO . scalarMulIO c n

-- As blsMSM does it, a pair whose point is infinity or whose scalar reduces
-- to zero is dropped: it adds nothing, and blst's batch conversion to affine
-- is then never given an infinity. For one pair blsMSM takes the scalar out of
-- blst's form again before the multiplication, which changes nothing.
multiScalarMul :: Curve p a -> [(Integer, ByteString)] -> ByteString
multiScalarMul c pairs = unsafeDupablePerformIO $ do
  live <- fmap concat . mapM keep $ pairs
  case live of
    [] -> pure (BS.cons 0xc0 (BS.replicate (compressedSize c - 1) 0))
    [(s, a)] -> do
      reduced <- buffer scalarSize $ \sc -> scalarInto s sc >> scalarToInteger sc
      scalarMulIO c reduced a
    _ -> pippenger c live
  where
    keep (s, a) = withPoint c a $ \p -> do
      infinite <- cIsInf c p
      pure [(s `mod` groupOrder, a) | infinite == 0, s `mod` groupOrder /= 0]

-- The points are uncompressed side by side and converted to affine in one
-- call. blst walks the affine points through an array of pointers whose first
-- entry is the block and whose second is null, and reads the scalars through
-- one pointer each. 255 bits is enough for a scalar below the group order.
pippenger :: Curve p a -> [(Integer, ByteString)] -> IO ByteString
pippenger c live =
  buffer (n * pointSize c) $ \points ->
    buffer (n * scalarSize) $ \scalars ->
      buffer (n * ptrSize) $ \pointPtrs ->
        buffer (n * ptrSize) $ \scalarPtrs -> do
          forM_ (zip [0 ..] live) $ \(i, (s, a)) -> do
            let pp = points `plusPtr` (i * pointSize c)
                sp = scalars `plusPtr` (i * scalarSize)
            ok <- uncompressInto c False a pp
            unless ok $ error "Cardano.UPLC.Crypto.Bls: a held point does not uncompress"
            scalarInto s sp
            pokeElemOff pointPtrs i pp
            pokeElemOff scalarPtrs i sp
          buffer (n * affineSize c) $ \affines -> do
            cToAffines c affines (castPtr pointPtrs) count
            buffer (2 * ptrSize) $ \vector -> do
              pokeElemOff vector 0 affines
              pokeElemOff vector 1 nullPtr
              scratchBytes <- cScratchSize c count
              buffer (fromIntegral scratchBytes) $ \scratch -> buffer (pointSize c) $ \out -> do
                cPippenger c out (castPtr vector) count (castPtr scalarPtrs) 255 scratch
                compressPoint c out
  where
    n = length live
    count = fromIntegral n :: CSize

-- Pairings -----------------------------------------------------------------

-- The Miller loop works on affine points, and blst takes the G2 point first.
millerLoopBytes :: ByteString -> ByteString -> ByteString
millerLoopBytes a b = unsafeDupablePerformIO $
  withPoint g1 a $ \p -> withPoint g2 b $ \q ->
    buffer (affineSize g1) $ \ap -> buffer (affineSize g2) $ \aq -> do
      cToAffine g1 ap p
      cToAffine g2 aq q
      buffer fp12Size $ \ret -> do
        c_miller_loop ret aq ap
        BS.packCStringLen (castPtr ret, fp12Size)

-- The 576 bytes of a result are copied into aligned memory before blst reads
-- them as field elements.
withFp12 :: ByteString -> (Ptr Fp12 -> IO r) -> IO r
withFp12 bytes k
  | BS.length bytes /= fp12Size = error "Cardano.UPLC.Crypto.Bls: a pairing result has the wrong size"
  | otherwise = BU.unsafeUseAsCStringLen bytes $ \(src, _) -> buffer fp12Size $ \dst -> do
      copyBytes dst (castPtr src) fp12Size
      k dst

mulFp12 :: ByteString -> ByteString -> ByteString
mulFp12 a b = unsafeDupablePerformIO $
  withFp12 a $ \pa -> withFp12 b $ \pb -> buffer fp12Size $ \ret -> do
    c_fp12_mul ret pa pb
    BS.packCStringLen (castPtr ret, fp12Size)

-- Compared after the final exponentiation. Two results of equal pairings
-- agree there, though their bytes may differ.
finalVerifyBytes :: ByteString -> ByteString -> Bool
finalVerifyBytes a b = unsafeDupablePerformIO $
  withFp12 a $ \pa -> withFp12 b $ \pb -> (/= 0) <$> c_fp12_finalverify pa pb

-- The C functions -----------------------------------------------------------

foreign import capi "blst.h blst_p1_add_or_double"
  c_g1_add_or_double ::
    Ptr P1 -> Ptr P1 -> Ptr P1 -> IO ()

foreign import capi "blst.h blst_p1_cneg"
  c_g1_cneg ::
    Ptr P1 -> CBool -> IO ()

foreign import capi "blst.h blst_p1_mult"
  c_g1_mult ::
    Ptr P1 -> Ptr P1 -> Ptr Scalar -> CSize -> IO ()

foreign import capi "blst.h blst_p1_is_equal"
  c_g1_is_equal ::
    Ptr P1 -> Ptr P1 -> IO CBool

foreign import capi "blst.h blst_p1_compress"
  c_g1_compress ::
    Ptr Word8 -> Ptr P1 -> IO ()

foreign import capi "blst.h blst_p1_uncompress"
  c_g1_uncompress ::
    Ptr A1 -> Ptr Word8 -> IO CInt

foreign import capi "blst.h blst_p1_from_affine"
  c_g1_from_affine ::
    Ptr P1 -> Ptr A1 -> IO ()

foreign import capi "blst.h blst_p1_in_g1"
  c_g1_in_group ::
    Ptr P1 -> IO CBool

foreign import capi "blst.h blst_hash_to_g1"
  c_g1_hash_to ::
    Ptr P1 -> Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> IO ()

foreign import capi "blst.h blst_p1_to_affine"
  c_g1_to_affine ::
    Ptr A1 -> Ptr P1 -> IO ()

foreign import capi "blst.h blst_p1_is_inf"
  c_g1_is_inf ::
    Ptr P1 -> IO CBool

foreign import capi "blst.h blst_p1s_to_affine"
  c_g1_to_affines ::
    Ptr A1 -> Ptr () -> CSize -> IO ()

foreign import capi "blst.h blst_p1s_mult_pippenger"
  c_g1_pippenger ::
    Ptr P1 -> Ptr () -> CSize -> Ptr () -> CSize -> Ptr () -> IO ()

foreign import capi "blst.h blst_p1s_mult_pippenger_scratch_sizeof"
  c_g1_scratch_size ::
    CSize -> IO CSize

foreign import capi "blst.h blst_p2_add_or_double"
  c_g2_add_or_double ::
    Ptr P2 -> Ptr P2 -> Ptr P2 -> IO ()

foreign import capi "blst.h blst_p2_cneg"
  c_g2_cneg ::
    Ptr P2 -> CBool -> IO ()

foreign import capi "blst.h blst_p2_mult"
  c_g2_mult ::
    Ptr P2 -> Ptr P2 -> Ptr Scalar -> CSize -> IO ()

foreign import capi "blst.h blst_p2_is_equal"
  c_g2_is_equal ::
    Ptr P2 -> Ptr P2 -> IO CBool

foreign import capi "blst.h blst_p2_compress"
  c_g2_compress ::
    Ptr Word8 -> Ptr P2 -> IO ()

foreign import capi "blst.h blst_p2_uncompress"
  c_g2_uncompress ::
    Ptr A2 -> Ptr Word8 -> IO CInt

foreign import capi "blst.h blst_p2_from_affine"
  c_g2_from_affine ::
    Ptr P2 -> Ptr A2 -> IO ()

foreign import capi "blst.h blst_p2_in_g2"
  c_g2_in_group ::
    Ptr P2 -> IO CBool

foreign import capi "blst.h blst_hash_to_g2"
  c_g2_hash_to ::
    Ptr P2 -> Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> IO ()

foreign import capi "blst.h blst_p2_to_affine"
  c_g2_to_affine ::
    Ptr A2 -> Ptr P2 -> IO ()

foreign import capi "blst.h blst_p2_is_inf"
  c_g2_is_inf ::
    Ptr P2 -> IO CBool

foreign import capi "blst.h blst_p2s_to_affine"
  c_g2_to_affines ::
    Ptr A2 -> Ptr () -> CSize -> IO ()

foreign import capi "blst.h blst_p2s_mult_pippenger"
  c_g2_pippenger ::
    Ptr P2 -> Ptr () -> CSize -> Ptr () -> CSize -> Ptr () -> IO ()

foreign import capi "blst.h blst_p2s_mult_pippenger_scratch_sizeof"
  c_g2_scratch_size ::
    CSize -> IO CSize

foreign import capi "blst.h blst_scalar_from_bendian"
  c_scalar_from_bendian ::
    Ptr Scalar -> Ptr Word8 -> IO ()

foreign import capi "blst.h blst_bendian_from_scalar"
  c_bendian_from_scalar ::
    Ptr Word8 -> Ptr Scalar -> IO ()

foreign import capi "blst.h blst_miller_loop"
  c_miller_loop ::
    Ptr Fp12 -> Ptr A2 -> Ptr A1 -> IO ()

foreign import capi "blst.h blst_fp12_mul"
  c_fp12_mul ::
    Ptr Fp12 -> Ptr Fp12 -> Ptr Fp12 -> IO ()

foreign import capi "blst.h blst_fp12_finalverify"
  c_fp12_finalverify ::
    Ptr Fp12 -> Ptr Fp12 -> IO CBool

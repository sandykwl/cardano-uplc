{- | The constructors of the three BLS12-381 value types, for the package that
computes with them. A program only ever meets these types through
"Cardano.UPLC.Bls", where the constructors are hidden.

@since 0.1.0
-}
module Cardano.UPLC.Bls.Internal (
  G1Element (..),
  G2Element (..),
  MlResult (..),
) where

import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)

{- | A point of the first group, held as its 48 compressed bytes.

The compressed form is canonical, so the derived equality is equality of
points, and printing it as hex is what plutus-core prints. The constructor is
not checked: only bytes that came from a validated point, such as the result
of @uncompress@, belong in it.

@since 0.1.0
-}
newtype G1Element = G1Element ByteString
  deriving stock
    ( -- | @since 0.1.0
      Eq
    )

-- | @since 0.1.0
instance Show G1Element where
  show (G1Element bytes) = hex bytes

{- | A point of the second group, held as its 96 compressed bytes, with the
same rules as 'G1Element'.

@since 0.1.0
-}
newtype G2Element = G2Element ByteString
  deriving stock
    ( -- | @since 0.1.0
      Eq
    )

-- | @since 0.1.0
instance Show G2Element where
  show (G2Element bytes) = hex bytes

{- | The result of a Miller loop, held as the 576 raw bytes of the field
element.

Equality is that of the bytes, which is how plutus-core compares them. It is
not the equality of the pairing: two results that @finalVerify@ calls equal
can have different bytes. The layout belongs to the library that built the
value, so it means nothing outside the process that made it.

@since 0.1.0
-}
newtype MlResult = MlResult ByteString
  deriving stock
    ( -- | @since 0.1.0
      Eq
    )

-- | @since 0.1.0
instance Show MlResult where
  show _ = "<opaque>"

hex :: ByteString -> String
hex bytes = "0x" ++ concatMap byte (BS.unpack bytes)
  where
    byte :: Word8 -> String
    byte w = [digit (w `shiftR` 4), digit (w .&. 15)]
    digit n = "0123456789abcdef" !! fromIntegral n

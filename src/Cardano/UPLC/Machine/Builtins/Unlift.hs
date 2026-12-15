{- | Reading a builtin's arguments out of machine values. A value that is not
a constant, and a constant of another type, are the same failure,
'ArgumentType'. A list is read by its declared element type, so an empty list
of the wrong type fails as plutus-core's does.

@since 0.1.0
-}
module Cardano.UPLC.Machine.Builtins.Unlift (
  constant,
  integer,
  byteString,
  bool,
  integerList,
  g1,
  g2,
  mlResult,
  g1List,
  g2List,
) where

import Data.ByteString (ByteString)
import Cardano.UPLC.Bls (G1Element, G2Element, MlResult)
import Cardano.UPLC.Constant (Constant (..))
import Cardano.UPLC.Machine.Builtins.Error (BuiltinError (..))
import Cardano.UPLC.Machine.CekValue (CekValue (..))
import Cardano.UPLC.Ty (Ty (..))

constant :: CekValue -> Either BuiltinError Constant
constant = \case
  VCon c -> Right c
  _ -> Left ArgumentType

integer :: CekValue -> Either BuiltinError Integer
integer v = constant v >>= \case
  CInteger n -> Right n
  _ -> Left ArgumentType

byteString :: CekValue -> Either BuiltinError ByteString
byteString v = constant v >>= \case
  CByteString s -> Right s
  _ -> Left ArgumentType

bool :: CekValue -> Either BuiltinError Bool
bool v = constant v >>= \case
  CBool b -> Right b
  _ -> Left ArgumentType

g1 :: CekValue -> Either BuiltinError G1Element
g1 v = constant v >>= \case
  CBLS12_381_G1_Element p -> Right p
  _ -> Left ArgumentType

g2 :: CekValue -> Either BuiltinError G2Element
g2 v = constant v >>= \case
  CBLS12_381_G2_Element p -> Right p
  _ -> Left ArgumentType

mlResult :: CekValue -> Either BuiltinError MlResult
mlResult v = constant v >>= \case
  CBLS12_381_MlResult r -> Right r
  _ -> Left ArgumentType

-- A constant list can be built with an element that is not of the declared
-- type, though the decoder never does, so each element is read again.
listOf :: Ty -> (Constant -> Maybe a) -> CekValue -> Either BuiltinError [a]
listOf ty element v = constant v >>= \case
  CList t xs | t == ty -> maybe (Left ArgumentType) Right (traverse element xs)
  _ -> Left ArgumentType

integerList :: CekValue -> Either BuiltinError [Integer]
integerList = listOf TyInteger $ \case
  CInteger n -> Just n
  _ -> Nothing

g1List :: CekValue -> Either BuiltinError [G1Element]
g1List = listOf TyBLS12_381_G1_Element $ \case
  CBLS12_381_G1_Element p -> Just p
  _ -> Nothing

g2List :: CekValue -> Either BuiltinError [G2Element]
g2List = listOf TyBLS12_381_G2_Element $ \case
  CBLS12_381_G2_Element p -> Just p
  _ -> Nothing

-- @inline Erl.Data.Variant.on arity=2
-- @inline Erl.Data.Variant.prj arity=3
-- @inline Snapshot.Erl.Data.VariantGuard.noInline never

-- @expected {1, 0, 0, 0}
module Snapshot.Erl.Data.VariantGuard where

import Prelude

import Data.Maybe (Maybe(..))
import Erl.Data.Tuple (Tuple4, tuple4)
import Erl.Data.Variant (Variant, inj, prj)
import Type.Proxy (Proxy(..))

data Format = Id3 | Klv

newtype MetadataMetadata = MetadataMetadata { format :: Format }

newtype Metadata = Metadata { representation :: Variant (metadata :: MetadataMetadata, scte35 :: Int) }

-- A pattern guard that projects a variant out of a record in a Maybe and then
-- matches a constructor in its value: the converter writes it as one `if`
-- guard, and the reads into the variant's value must not become a binding
-- inside that guard.
isId3 :: Maybe Metadata -> Int
isId3 m
  | Just (Metadata { representation }) <- m
  , Just (MetadataMetadata { format: Id3 }) <- prj (Proxy :: _ "metadata") representation = 1
  | otherwise = 0

noInline :: forall a. a -> a
noInline a = a

result :: Tuple4 Int Int Int Int
result = tuple4
  (noInline isId3 (Just (Metadata { representation: inj (Proxy :: _ "metadata") (MetadataMetadata { format: Id3 }) })))
  (noInline isId3 (Just (Metadata { representation: inj (Proxy :: _ "metadata") (MetadataMetadata { format: Klv }) })))
  (noInline isId3 (Just (Metadata { representation: inj (Proxy :: _ "scte35") 5 })))
  (noInline isId3 Nothing)

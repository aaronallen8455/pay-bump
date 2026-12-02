{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE FunctionalDependencies #-}
module Payload.Extend.Generics.Lens
  ( module Generics
  , baseLens
  , extLens
  ) where

import           Data.Coerce
import           Data.Functor.Const
import           Data.Functor.Identity
import           Data.Generics.Internal.VL
import           Data.Generics.Product.Fields
import           Data.Proxy
import           Payload.Extend.Generics as Generics

--------------------------------------------------------------------------------
-- AtPath
--------------------------------------------------------------------------------

instance {-# OVERLAPPING #-}
  ( a ~ AtPathFieldType sym (AtPath x path)
  , b ~ AtPathFieldType sym (AtPath x' path')
  , x' ~ AtPathSetInner sym path b
  , x ~ AtPathSetInner sym path' a
  , path ~ path'
  , Coercible x a
  , Coercible b (AtPath x' path')
  ) => HasField sym (AtPath x path) (AtPath x' path') a b where
  field f s = coerce <$> f (coerce s)

instance {-# OVERLAPPING #-}
  HasField sym (AtPath a path) (AtPath a path) res res
  => HasField' sym (AtPath a path) res where
  field' = field @sym

--------------------------------------------------------------------------------
-- ExtendWith
--------------------------------------------------------------------------------

instance {-# OVERLAPPING #-}
  ( RequireGeneric l
  , RequireGeneric r
  , frS ~ GetFieldFromExtended sym l r
  , frT ~ GetFieldFromExtended sym l' r'
  , a ~ FieldResultToType frS
  , b ~ FieldResultToType frT
  , p ~ PresenceOf frS
  , p ~ PresenceOf frT
  , HasFieldAux sym p (l `ExtendWith` r) (l' `ExtendWith` r') a b
  ) => HasField sym (l `ExtendWith` r) (l' `ExtendWith` r') a b where
  field = fieldAux (Proxy @sym) (Proxy @p)

instance {-# OVERLAPPING #-}
  HasField sym (b `ExtendWith` ext) (b `ExtendWith` ext) res res
  => HasField' sym (b `ExtendWith` ext) res where
  field' = field @sym

class HasFieldAux sym (p :: Presence) s t a b
    | sym p s -> a, sym p t -> b, sym p s b -> t, sym p t a -> s where
  fieldAux :: Proxy sym -> Proxy p -> Lens s t a b

instance (HasField sym l l' a b, r ~ r')
    => HasFieldAux sym InLeft (l `ExtendWith` r) (l' `ExtendWith` r') a b where
  fieldAux _ _ = baseLens . field @sym

instance (HasField sym r r' a b, l ~ l')
    => HasFieldAux sym InRight (l `ExtendWith` r) (l' `ExtendWith` r') a b where
  fieldAux _ _ = extLens . field @sym

-- | A field present in both halves: the new focus must itself be an
-- 'ExtendWith', and each half changes type independently.
instance
  ( HasField sym l l' la lb
  , HasField sym r r' ra rb
  , a ~ (la `ExtendWith` ra)
  , b ~ (lb `ExtendWith` rb)
  ) => HasFieldAux sym InBoth (l `ExtendWith` r) (l' `ExtendWith` r') a b where
  fieldAux _ _ f (l `ExtendWith` r) =
    (\(lb `ExtendWith` rb) -> setL lb `ExtendWith` setR rb)
      <$> f (getL `ExtendWith` getR)
    where
      getL = getConst (field @sym @l @l' @la @lb Const l)
      getR = getConst (field @sym @r @r' @ra @rb Const r)
      setL x = runIdentity (field @sym @l @l' @la @lb (const (Identity x)) l)
      setR x = runIdentity (field @sym @r @r' @ra @rb (const (Identity x)) r)

baseLens :: Lens (b `ExtendWith` e) (b' `ExtendWith` e) b b'
baseLens = lens (\(b `ExtendWith` _) -> b) (\(_ `ExtendWith` e) b -> b `ExtendWith` e)

extLens :: Lens (b `ExtendWith` e) (b `ExtendWith` e') e e'
extLens = lens (\(_ `ExtendWith` e) -> e) (\(b `ExtendWith` _) e -> b `ExtendWith` e)

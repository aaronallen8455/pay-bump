{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE FunctionalDependencies #-}
module Payload.Extend.Generics.Optics
  ( module Generics
  , baseLens
  , extLens
  ) where

import           Data.Coerce
import           Data.Generics.Product.Fields
import           Data.Proxy
import           Optics.Core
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
  field = lens coerce (\_ b -> coerce b)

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
  fieldAux _ _ = baseLens % field @sym

instance (HasField sym r r' a b, l ~ l')
    => HasFieldAux sym InRight (l `ExtendWith` r) (l' `ExtendWith` r') a b where
  fieldAux _ _ = extLens % field @sym

-- | A field present in both halves: the new focus must itself be an
-- 'ExtendWith', and each half changes type independently.
instance
  ( HasField sym l l' la lb
  , HasField sym r r' ra rb
  , a ~ (la `ExtendWith` ra)
  , b ~ (lb `ExtendWith` rb)
  ) => HasFieldAux sym InBoth (l `ExtendWith` r) (l' `ExtendWith` r') a b where
  fieldAux _ _ = lens getter setter
    where
      getter (l `ExtendWith` r) =
        view (getting (field @sym @l @l' @la @lb)) l
          `ExtendWith` view (getting (field @sym @r @r' @ra @rb)) r
      setter (l `ExtendWith` r) (lb `ExtendWith` rb) =
        set (field @sym @l @l' @la @lb) lb l
          `ExtendWith` set (field @sym @r @r' @ra @rb) rb r

--------------------------------------------------------------------------------
-- Overloaded labels
--------------------------------------------------------------------------------

-- | optics-core resolves @#field@ through its own generic 'LabelOptic'
-- instance, which inspects the 'ExtendWith' / 'AtPath' constructor directly.
-- These instances route labels through 'HasField' instead.
instance {-# OVERLAPPING #-}
  ( k ~ A_Lens
  , HasField name (l `ExtendWith` r) (l' `ExtendWith` r') a b
  ) => LabelOptic name k (l `ExtendWith` r) (l' `ExtendWith` r') a b where
  labelOptic = field @name

instance {-# OVERLAPPING #-}
  ( k ~ A_Lens
  , HasField name (AtPath x path) (AtPath x' path') a b
  ) => LabelOptic name k (AtPath x path) (AtPath x' path') a b where
  labelOptic = field @name

baseLens :: Lens (l `ExtendWith` r) (l' `ExtendWith` r) l l'
baseLens = lens (\(l `ExtendWith` _) -> l) (\(_ `ExtendWith` r) l -> l `ExtendWith` r)

extLens :: Lens (l `ExtendWith` r) (l `ExtendWith` r') r r'
extLens = lens (\(_ `ExtendWith` r) -> r) (\(l `ExtendWith` _) r -> l `ExtendWith` r)

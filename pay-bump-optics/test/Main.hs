{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedLabels #-}
module Main (main) where

import           Data.Generics.Product.Fields
import           GHC.Generics
import           Optics.Core
import           Test.Tasty
import           Test.Tasty.HUnit

import           Payload.Extend.Generics.Optics

main :: IO ()
main = defaultMain $
  testGroup "pay-bump-optics"
    [ testGroup "plain"
      [ testCase "view left only" $
          plain ^. field' @"b1f1" @?= "b1f1"
      , testCase "view right only" $
          plain ^. field' @"e1f1" @?= 1
      , testCase "view both" $
          plain ^. field' @"b1f3" @?= (b2 `ExtendWith` e2)
      , testCase "view nested" $ do
          plain ^. field' @"b1f3" % field' @"b2f2" @?= Just "b2f2"
          plain ^. field' @"b1f3" % field' @"e2f1" @?= False
          plain ^. field' @"b1f3" % field' @"b2f1"
            @?= ([b3_1, b3_2] `ExtendWith` [e3_1, e3_2])
      , testCase "set left only" $
          (field' @"b1f1" .~ "new") plain
            @?= (B1 "new" True b2 `ExtendWith` e1)
      , testCase "set right only" $
          (field' @"e1f1" .~ 5) plain
            @?= (b1 `ExtendWith` E1 5 e2)
      , testCase "set both" $ do
          let newB2 = B2 [] Nothing
              newE2 = E2 [] True
          (field' @"b1f3" .~ (newB2 `ExtendWith` newE2)) plain
            @?= (B1 "b1f1" True newB2 `ExtendWith` E1 1 newE2)
      , testCase "set nested" $ do
          (field' @"b1f3" % field' @"b2f2" .~ Nothing) plain
            @?= (B1 "b1f1" True (B2 [b3_1, b3_2] Nothing) `ExtendWith` e1)
          (field' @"b1f3" % field' @"e2f1" .~ True) plain
            @?= (b1 `ExtendWith` E1 1 (E2 [e3_1, e3_2] True))
      , testCase "over" $
          over (field' @"e1f1") (+ 10) plain
            @?= (b1 `ExtendWith` E1 11 e2)
      , testCase "lens laws" $ do
          (field' @"b1f3" .~ (plain ^. field' @"b1f3")) plain @?= plain
          let v = B2 [] Nothing `ExtendWith` E2 [] True
          (field' @"b1f3" .~ v) plain ^. field' @"b1f3" @?= v
      ]
    , testGroup "atPath"
      [ testCase "view" $ do
          atPath ^. field' @"b1f1" @?= "b1f1"
          atPath ^. field' @"e1f1" @?= 1
          atPath ^. field' @"b1f3" % field' @"b2f2" @?= Just "b2f2"
          atPath ^. field' @"b1f3" % field' @"e2f1" @?= False
          atPath ^. field' @"b1f3" % field' @"b2f1"
            @?= ([b3_1, b3_2] `ExtendWith` [e3_1, e3_2])
      , testCase "view AtPath directly" $ do
          AtPath @_ @'[Req "e1f1"] (1 :: Int) ^. field' @"e1f1" @?= 1
          let nested = AtPath @_ @'[Req "b1f3", Req "e2f1"] False
          nested ^. field' @"b1f3" % field' @"e2f1" @?= False
      , testCase "set" $ do
          (field' @"e1f1" .~ 7) atPath @?= mkAtPath b1 7 False [e3_1, e3_2]
          (field' @"b1f3" % field' @"e2f1" .~ True) atPath
            @?= mkAtPath b1 1 True [e3_1, e3_2]
          (field' @"b1f3" % field' @"b2f2" .~ Nothing) atPath
            @?= mkAtPath (B1 "b1f1" True (B2 [b3_1, b3_2] Nothing)) 1 False [e3_1, e3_2]
      , testCase "set both through array path" $ do
          let newB3s = [B3 9.9]
              newE3s = [E3 Nothing]
          (field' @"b1f3" % field' @"b2f1" .~ (newB3s `ExtendWith` newE3s)) atPath
            @?= mkAtPath (B1 "b1f1" True (B2 newB3s (Just "b2f2"))) 1 False newE3s
      , testCase "set AtPath directly" $
          (field' @"e1f1" .~ 3) (AtPath @_ @'[Req "e1f1"] (1 :: Int))
            @?= AtPath 3
      ]
    , testGroup "labels"
      [ testCase "view" $ do
          plain ^. #b1f1 @?= "b1f1"
          plain ^. #e1f1 @?= 1
          plain ^. #b1f3 % #b2f2 @?= Just "b2f2"
          plain ^. #b1f3 % #b2f1
            @?= ([b3_1, b3_2] `ExtendWith` [e3_1, e3_2])
          atPath ^. #b1f3 % #e2f1 @?= False
          AtPath @_ @'[Req "e1f1"] (1 :: Int) ^. #e1f1 @?= 1
      , testCase "set" $ do
          (#b1f3 % #e2f1 .~ True) plain
            @?= (b1 `ExtendWith` E1 1 (E2 [e3_1, e3_2] True))
          (#b1f3 % #e2f1 .~ True) atPath
            @?= mkAtPath b1 1 True [e3_1, e3_2]
      , testCase "plain records still use the built-in instance" $
          b1 ^. #b1f1 @?= "b1f1"
      ]
    , testGroup "type-changing"
      [ testCase "set left only" $
          (field @"pf1" .~ "s") poly
            @?= (PB "s" "pf2" (PS 1) `ExtendWith` PE 2 (PSE False))
      , testCase "over right only" $
          over (field @"pe1") show poly
            @?= (pb `ExtendWith` PE "2" (PSE False))
      , testCase "set both" $
          (field @"shared" .~ (PS "x" `ExtendWith` PSE 'c')) poly
            @?= (PB 1 "pf2" (PS "x") `ExtendWith` PE 2 (PSE 'c'))
      , testCase "over nested through both" $ do
          over (field @"shared" % field @"sx") show poly
            @?= (PB 1 "pf2" (PS "1") `ExtendWith` pe)
          over (field @"shared" % field @"sy") not poly @?= (pb `ExtendWith` PE 2 (PSE True))
      , testCase "target type is inferred" $ do
          let r = (field @"pf1" .~ "s") poly
          r ^. field @"pf1" @?= "s"
          r ^. field @"pe1" @?= 2
      , testCase "nested ExtendWith" $
          (field @"pe1" .~ True) (poly `ExtendWith` Tag "t")
            @?= ((pb `ExtendWith` PE True (PSE False)) `ExtendWith` Tag "t")
      , testCase "labels" $ do
          (#pf1 .~ True) poly
            @?= (PB True "pf2" (PS 1) `ExtendWith` pe)
          over (#shared % #sx) show poly
            @?= (PB 1 "pf2" (PS "1") `ExtendWith` pe)
          over (#shared % #extra) not
              (pb `ExtendWith` AtPath @_ @'[Req "shared", Req "extra"] False)
            @?= (pb `ExtendWith` AtPath True)
      , testCase "AtPath directly" $ do
          (field @"k" .~ "s") (AtPath @_ @'[Req "k"] (1 :: Int))
            @?= AtPath "s"
          (field @"a" % field @"b" .~ True) (AtPath @_ @'[Req "a", Req "b"] (1 :: Int))
            @?= AtPath True
      , testCase "AtPath optional and array steps" $ do
          over (field @"a") (fmap (field @"b" .~ "s"))
              (AtPath @_ @'[Opt "a", Req "b"] (Just (1 :: Int)))
            @?= AtPath (Just "s")
          over (field @"a") (map (over (field @"b") show))
              (AtPath @_ @'[Arr "a", Req "b"] [1 :: Int, 2])
            @?= AtPath ["1", "2"]
      , testCase "AtPath within ExtendWith" $ do
          let x = pb `ExtendWith` AtPath @_ @'[Req "shared", Req "extra"] (0 :: Int)
          (field @"shared" % field @"extra" .~ True) x
            @?= (pb `ExtendWith` AtPath True)
          over (field @"shared" % field @"sx") show x
            @?= (PB 1 "pf2" (PS "1") `ExtendWith` AtPath 0)
      ]
    ]

data PB a s = PB { pf1 :: a, pf2 :: String, shared :: s }
  deriving stock (Generic, Eq, Show)

data PE e s = PE { pe1 :: e, shared :: s }
  deriving stock (Generic, Eq, Show)

newtype PS x = PS { sx :: x }
  deriving stock (Generic, Eq, Show)

newtype PSE y = PSE { sy :: y }
  deriving stock (Generic, Eq, Show)

newtype Tag = Tag { tag :: String }
  deriving stock (Generic, Eq, Show)

pb :: PB Int (PS Int)
pb = PB 1 "pf2" (PS 1)

pe :: PE Int (PSE Bool)
pe = PE 2 (PSE False)

poly :: PB Int (PS Int) `ExtendWith` PE Int (PSE Bool)
poly = pb `ExtendWith` pe

type AtPathExtended =
  B1
  `ExtendWith` AtPath Int '[Req "e1f1"]
  `ExtendWith` AtPath Bool '[Req "b1f3", Req "e2f1"]
  `ExtendWith` AtPath [E3] '[Req "b1f3", Arr "b2f1"]

mkAtPath :: B1 -> Int -> Bool -> [E3] -> AtPathExtended
mkAtPath b i e es =
  b `ExtendWith` AtPath i `ExtendWith` AtPath e `ExtendWith` AtPath es

atPath :: AtPathExtended
atPath = mkAtPath b1 1 False [e3_1, e3_2]

plain :: B1 `ExtendWith` E1
plain = b1 `ExtendWith` e1

data B1 = B1
  { b1f1 :: String
  , b1f2 :: Bool
  , b1f3 :: B2
  } deriving stock (Generic, Eq, Show)

b1 :: B1
b1 = B1
  { b1f1 = "b1f1"
  , b1f2 = True
  , b1f3 = b2
  }

data E1 = E1
  { e1f1 :: Int
  , b1f3 :: E2
  } deriving stock (Generic, Eq, Show)

e1 :: E1
e1 = E1
  { e1f1 = 1
  , b1f3 = e2
  }

data B2 = B2
  { b2f1 :: [B3]
  , b2f2 :: Maybe String
  } deriving stock (Generic, Eq, Show)

b2 :: B2
b2 = B2
  { b2f1 = [b3_1, b3_2]
  , b2f2 = Just "b2f2"
  }

data E2 = E2
  { b2f1 :: [E3]
  , e2f1 :: Bool
  } deriving stock (Generic, Eq, Show)

e2 :: E2
e2 = E2
  { b2f1 = [e3_1, e3_2]
  , e2f1 = False
  }

newtype B3 = B3
  { b3f1 :: Double
  } deriving stock (Generic, Eq, Show)

b3_1 :: B3
b3_1 = B3 { b3f1 = 3.1 }

b3_2 :: B3
b3_2 = B3 { b3f1 = 3.2 }

newtype E3 = E3
  { e3f1 :: Maybe Bool
  } deriving stock (Generic, Eq, Show)

e3_1 :: E3
e3_1 = E3 { e3f1 = Just True }

e3_2 :: E3
e3_2 = E3 { e3f1 = Just False }

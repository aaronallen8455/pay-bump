{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DataKinds #-}
module Main (main) where

import           GHC.Generics hiding (C1)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Payload.Extend.Generics

main :: IO ()
main = defaultMain $
  testGroup "pay-bump"
    [ testGroup "plain"
      [ testCase "HasField" $ do
          let x = b1 `ExtendWith` e1
          x.b1f1 @?= c1.b1f1
          x.e1f1 @?= c1.e1f1
          x.b1f3 @?= (b2 `ExtendWith` e2)
          x.b1f3.b2f2 @?= c1.b1f3.b2f2
      , testCase "HasField with balanced product rep" $ do
          let x = b4 `ExtendWith` e4
          x.b4f1 @?= b4.b4f1
          x.b4f2 @?= (b4.b4f2 `ExtendWith` e4.b4f2)
          x.b4f3 @?= b4.b4f3
          x.b4f4 @?= b4.b4f4
          x.e4f1 @?= e4.e4f1
      ]
    , let extended = b1
            `ExtendWith`
            AtPath @_ @'[Req "e1f1"] (1 :: Int)
            `ExtendWith`
            AtPath @_ @'[Req "b1f3", Req "e2f1"] False
            `ExtendWith`
            AtPath @_ @'[Req "b1f3", Arr "b2f1"] [e3_1, e3_2]
      in testGroup "atPath"
      [ testCase "HasField" $ do
          extended.b1f1 @?= c1.b1f1
          extended.e1f1 @?= c1.e1f1
          extended.b1f3 @?= (b2 `ExtendWith` AtPath e2.e2f1 `ExtendWith` AtPath e2.b2f1)
          extended.b1f3.b2f2 @?= c1.b1f3.b2f2
      ]
    ]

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

data C1 = C1
  { b1f1 :: String
  , b1f2 :: Bool
  , b1f3 :: C2
  , e1f1 :: Int
  } deriving stock (Generic, Eq, Show)

c1 :: C1
c1 = C1
  { b1f1 = b1.b1f1
  , b1f2 = b1.b1f2
  , b1f3 = c2
  , e1f1 = e1.e1f1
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

data C2 = C2
  { b2f1 :: [C3]
  , b2f2 :: Maybe String
  , e2f1 :: Bool
  } deriving stock (Generic, Eq, Show)

c2 :: C2
c2 = C2
  { b2f1 = [c3_1, c3_2]
  , b2f2 = b2.b2f2
  , e2f1 = e2.e2f1
  }

newtype B3 = B3
  { b3f1 :: Double
  } deriving stock (Generic, Eq, Show)

b3_1 :: B3
b3_1 = B3
  { b3f1 = 3.1
  }

b3_2 :: B3
b3_2 = B3
  { b3f1 = 3.2
  }

newtype E3 = E3
  { e3f1 :: Maybe Bool
  } deriving stock (Generic, Eq, Show)

e3_1 :: E3
e3_1 = E3
  { e3f1 = Just True
  }

e3_2 :: E3
e3_2 = E3
  { e3f1 = Just False
  }

data C3 = C3
  { b3f1 :: Double
  , e3f1 :: Maybe Bool
  } deriving stock (Generic, Eq, Show)

c3_1 :: C3
c3_1 = C3
  { b3f1 = b3_1.b3f1
  , e3f1 = e3_1.e3f1
  }

c3_2 :: C3
c3_2 = C3
  { b3f1 = b3_2.b3f1
  , e3f1 = e3_2.e3f1
  }

data B4 = B4
  { b4f1 :: Int
  , b4f2 :: Bool
  , b4f3 :: String
  , b4f4 :: Double
  } deriving stock (Generic, Eq, Show)

b4 :: B4
b4 = B4
  { b4f1 = 4
  , b4f2 = True
  , b4f3 = "b4f3"
  , b4f4 = 4.4
  }

data E4 = E4
  { e4f1 :: Int
  , b4f2 :: Bool
  } deriving stock (Generic, Eq, Show)

e4 :: E4
e4 = E4
  { e4f1 = 5
  , b4f2 = False
  }

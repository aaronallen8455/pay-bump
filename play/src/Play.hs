{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DeriveAnyClass #-}
module Play where

import           Data.Aeson
import           Data.Aeson.Encode.Pretty
import qualified Data.ByteString.Lazy as BSL
import           GHC.Generics (Generic)
import           Data.Text
import           Payload.Extend.Generics.Lens
import           Control.Lens
import           Data.Generics.Product.Fields
import           Data.Generics.Labels
import           Data.Function

order :: Order
order = Order
  { freightCost = 25.5
  , supplier = Supplier
    { name = "Acme Corp"
    , address = Address
      { city = "Springfield"
      , state = "IL"
      , zip = "62701"
      , street = "123 Main St"
      }
    }
  , items =
    [ Item
      { sku = "WIDGET-001"
      , listCost = 9.99
      , description = "Standard widget"
      }
    , Item
      { sku = "GADGET-002"
      , listCost = 24.5
      , description = "Deluxe gadget"
      }
    ]
  , state = Pending
  }

orderExt :: OrderExt
orderExt = OrderExt
  { supplier = SupplierExt
    { address = AddressExt
      { country = "USA"
      }
    , dunsNumber = "123456789"
    }
  , state = Open2
  , items =
    [ ItemExt
      { quantity = 4
      }
    , ItemExt
      { quantity = 1
      }
    ]
  }

extendedOrder :: Order `ExtendWith` OrderExt
extendedOrder = order `ExtendWith` orderExt

--------------------------------------------------------------------------------
-- Order
--------------------------------------------------------------------------------

data Order = Order
  { freightCost :: Double
  , supplier :: Supplier
  , items :: [Item]
  , state :: OrderState
  } deriving stock (Generic, Show)
    deriving anyclass (ToJSON, FromJSON)

data OrderExt = OrderExt
  { supplier :: SupplierExt
  , state :: RefinedState
  , items :: [ItemExt]
  } deriving stock (Generic, Show)
    deriving anyclass (ToJSON, FromJSON)

--------------------------------------------------------------------------------
-- OrderState
--------------------------------------------------------------------------------

data OrderState
  = Open
  | Closed
  | Pending
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON)

data RefinedState
  = Open2
  | Closed2
  deriving stock (Generic, Show)

refinedStateOptions :: Options
refinedStateOptions = defaultOptions
  { constructorTagModifier = Prelude.takeWhile (/= '2')
  }

instance ToJSON RefinedState where
  toJSON = genericToJSON refinedStateOptions
  toEncoding = genericToEncoding refinedStateOptions

instance FromJSON RefinedState where
  parseJSON = genericParseJSON refinedStateOptions

--------------------------------------------------------------------------------
-- Supplier
--------------------------------------------------------------------------------

data Supplier = Supplier
  { name :: Text
  , address :: Address
  } deriving stock (Generic, Show)
    deriving anyclass (ToJSON, FromJSON)

data SupplierExt = SupplierExt
  { address :: AddressExt
  , dunsNumber :: Text
  } deriving stock (Generic, Show)
    deriving anyclass (ToJSON, FromJSON)

data Address = Address
  { city :: Text
  , state :: Text
  , zip :: Text
  , street :: Text
  } deriving stock (Generic, Show)
    deriving anyclass (ToJSON, FromJSON)

newtype AddressExt = AddressExt
  { country :: Text
  } deriving stock (Generic, Show)
    deriving anyclass (ToJSON, FromJSON)

--------------------------------------------------------------------------------
-- Item
--------------------------------------------------------------------------------

data Item = Item
  { sku :: Text
  , listCost :: Double
  , description :: Text
  } deriving stock (Generic, Show)
    deriving anyclass (ToJSON, FromJSON)

newtype ItemExt = ItemExt
  { quantity :: Int
  } deriving stock (Generic, Show)
    deriving anyclass (ToJSON, FromJSON)

printJson :: ToJSON a => a -> IO ()
printJson = BSL.putStr . encodePretty

{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}
module Regression.Issue1059 (issue1059) where

import Data.Aeson
import Data.Functor.Identity (Identity (..))
import GHC.Generics (Generic1)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

-- Original reproducer from issue #1059
data Item f a = Item { root :: a, children :: f a }
  deriving (Eq, Show, Generic1)

instance FromJSON1 f => FromJSON1 (Item f) where
  liftParseJSON = genericLiftParseJSON defaultOptions

instance ToJSON1 f => ToJSON1 (Item f) where
  liftToJSON = genericLiftToJSON defaultOptions
  liftToEncoding = genericLiftToEncoding defaultOptions

instance (FromJSON1 f, FromJSON a) => FromJSON (Item f a) where
  parseJSON = parseJSON1

instance (ToJSON1 f, ToJSON a) => ToJSON (Item f a) where
  toJSON = toJSON1
  toEncoding = toEncoding1

data Content f a = Content { items :: f (Item f a) }
  deriving (Generic1)

deriving instance Eq (f (Item f a)) => Eq (Content f a)
deriving instance Show (f (Item f a)) => Show (Content f a)

instance (Functor f, FromJSON1 f) => FromJSON1 (Content f) where
  liftParseJSON = genericLiftParseJSON defaultOptions

instance (Functor f, ToJSON1 f) => ToJSON1 (Content f) where
  liftToJSON = genericLiftToJSON defaultOptions
  liftToEncoding = genericLiftToEncoding defaultOptions

instance (Functor f, FromJSON1 f, FromJSON a) => FromJSON (Content f a) where
  parseJSON = parseJSON1

instance (Functor f, ToJSON1 f, ToJSON a) => ToJSON (Content f a) where
  toJSON = toJSON1
  toEncoding = toEncoding1

-- Functor composition in a record field with omitNothingFields
newtype MaybeList a = MaybeList { mlItems :: Maybe [a] }
  deriving (Eq, Show, Generic1)

instance ToJSON1 MaybeList where
  liftToJSON = genericLiftToJSON defaultOptions { omitNothingFields = True }
  liftToEncoding = genericLiftToEncoding defaultOptions { omitNothingFields = True }

instance FromJSON1 MaybeList where
  liftParseJSON = genericLiftParseJSON defaultOptions { omitNothingFields = True }

instance ToJSON a => ToJSON (MaybeList a) where
  toJSON = toJSON1
  toEncoding = toEncoding1

instance FromJSON a => FromJSON (MaybeList a) where
  parseJSON = parseJSON1

-- Nested functor composition where inner type is omittable (Identity (Maybe a))
data NestedOmit a = NestedOmit { requiredField :: Int, nestedOpt :: Identity (Maybe a) }
  deriving (Eq, Show, Generic1)

instance ToJSON1 NestedOmit where
  liftToJSON = genericLiftToJSON defaultOptions { omitNothingFields = True }
  liftToEncoding = genericLiftToEncoding defaultOptions { omitNothingFields = True }

instance FromJSON1 NestedOmit where
  liftParseJSON = genericLiftParseJSON defaultOptions { omitNothingFields = True }

instance ToJSON a => ToJSON (NestedOmit a) where
  toJSON = toJSON1
  toEncoding = toEncoding1

instance FromJSON a => FromJSON (NestedOmit a) where
  parseJSON = parseJSON1

issue1059 :: TestTree
issue1059 = testGroup "Issue #1059"
  [ testCase "Content [] Int round-trip" $ do
      let val = Content [Item (1 :: Int) [2, 3], Item 4 []]
      assertEqual "toEncoding matches toJSON" (Just (toJSON val)) (decode (encode val))
      assertEqual "round-trip" (Right val) (eitherDecode (encode val))
  , testCase "MaybeList Nothing omitted" $ do
      let val = MaybeList (Nothing :: Maybe [Int])
      assertEqual "toJSON omits Nothing" (object []) (toJSON val)
      assertEqual "toEncoding omits Nothing" "{}" (encode val)
      assertEqual "decode empty object" (Right val) (eitherDecode "{}")
  , testCase "MaybeList Just round-trip" $ do
      let val = MaybeList (Just [1, 2 :: Int])
      assertEqual "toEncoding == toJSON" (encode (toJSON val)) (encode val)
      assertEqual "round-trip" (Right val) (eitherDecode (encode val))
  , testCase "Identity (Maybe a) omission propagates" $ do
      let val = NestedOmit 42 (Identity (Nothing :: Maybe Int))
      assertEqual "toJSON omits Identity Nothing" (object ["requiredField" .= (42 :: Int)]) (toJSON val)
      assertEqual "toEncoding omits Identity Nothing" "{\"requiredField\":42}" (encode val)
      assertEqual "decode omitted field" (Right val) (eitherDecode "{\"requiredField\":42}")
      let val2 = NestedOmit 42 (Identity (Just (7 :: Int)))
      assertEqual "round-trip Just" (Right val2) (eitherDecode (encode val2))
  ]

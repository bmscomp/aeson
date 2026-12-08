{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
module Regression.Issue1030 (issue1030) where

import Data.Aeson
import GHC.Generics (Generic)
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

data Tree = Node () [Tree]
  deriving (Eq, Show, Generic)

instance ToJSON Tree where
  toJSON     = genericToJSON defaultOptions { omitNothingFields = True }
  toEncoding = genericToEncoding defaultOptions { omitNothingFields = True }

instance FromJSON Tree where
  parseJSON = genericParseJSON defaultOptions { omitNothingFields = True }

mkTree :: Int -> Tree
mkTree 0 = Node () []
mkTree n = Node () [mkTree (n - 1)]

issue1030 :: TestTree
issue1030 = testGroup "Issue #1030"
  [ testCase "toEncoding matches toJSON" $ do
      let t = mkTree 5
      assertEqual "encoding matches toJSON" (encode (toJSON t)) (encode t)
      assertEqual "round-trip" (Right t) (eitherDecode (encode t))
  , localOption (mkTimeout 2000000) $ testCase "linear time for deep tree" $ do
      let t = mkTree 40
      assertEqual "round-trip depth 40" (Right t) (eitherDecode (encode t))
  ]

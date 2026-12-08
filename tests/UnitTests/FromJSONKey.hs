{-# LANGUAGE DeriveGeneric, DerivingVia, GADTs, GeneralizedNewtypeDeriving, OverloadedStrings #-}
module UnitTests.FromJSONKey (fromJSONKeyTests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, Assertion, assertFailure, (@?=))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (Down(..))
import Data.Text (Text)
import Data.Tagged (Tagged)
import Control.Applicative (Const)
import GHC.Generics (Generic)

import Data.Aeson

newtype MyText = MyText Text
    deriving (FromJSONKey)

newtype MyText' = MyText' Text

instance FromJSONKey MyText' where
    fromJSONKey = fmap MyText' fromJSONKey
    fromJSONKeyList = error "not used"

newtype DownText = DownText Text
  deriving (Eq, Ord) via (Down Text)
  deriving FromJSON via Text

-- Regression test for #1169: don't rewrite fmap coerce to coerce
instance FromJSONKey DownText where
  fromJSONKey = fmap w fromJSONKey
    where w = DownText ; {-# NOINLINE w #-}

-- Regression test for #1145: documentation examples for generic ToJSONKey/FromJSONKey compile and work
data Color = Red | Green | Blue
  deriving (Show, Read, Eq, Ord, Generic)

instance ToJSON Color
instance FromJSON Color

instance ToJSONKey Color where
  toJSONKey = genericToJSONKey defaultJSONKeyOptions

instance FromJSONKey Color where
  fromJSONKey = genericFromJSONKey defaultJSONKeyOptions

fromJSONKeyTests :: TestTree
fromJSONKeyTests = testGroup "FromJSONKey" $ fmap (testCase "-") fromJSONKeyAssertions

fromJSONKeyAssertions :: [Assertion]
fromJSONKeyAssertions =
    [ assertIsCoerce  "Text"            (fromJSONKey :: FromJSONKeyFunction Text)
    , assertIsCoerce  "Tagged Int Text" (fromJSONKey :: FromJSONKeyFunction (Tagged Int Text))
    , assertIsCoerce  "MyText"          (fromJSONKey :: FromJSONKeyFunction MyText)

    , assertIsText    "MyText'"         (fromJSONKey :: FromJSONKeyFunction MyText')
    , assertIsCoerce  "Const Text"      (fromJSONKey :: FromJSONKeyFunction (Const Text ()))

    , assertDecodedMapIsValid
    , assertGenericColorKeyRoundTrip
    ]
  where
    assertIsCoerce :: String -> FromJSONKeyFunction a -> Assertion
    assertIsCoerce _ FromJSONKeyCoerce = pure ()
    assertIsCoerce n _                 = assertFailure n

    assertIsText :: String -> FromJSONKeyFunction a -> Assertion
    assertIsText _ (FromJSONKeyText _) = pure ()
    assertIsText n _               = assertFailure n

-- Regression test for #1169 (see FromJSONKey DownText)
assertDecodedMapIsValid :: Assertion
assertDecodedMapIsValid = fmap Map.valid decodedMap @?= Just True
  where
    decodedMap = decode "{\"a\":\"a\",\"b\":\"b\"}" :: Maybe (Map DownText Text)

assertGenericColorKeyRoundTrip :: Assertion
assertGenericColorKeyRoundTrip = do
    let m = Map.fromList [(Red, 1 :: Int), (Green, 2), (Blue, 3)]
    eitherDecode (encode m) @?= Right m

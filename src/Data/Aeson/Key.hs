{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- |
-- Strong type for JSON keys.
--
-- @since 2.0.0.0

module Data.Aeson.Key (
    Key,
    fromString,
    toString,
    toText,
    fromText,
    coercionToText,
    toShortText,
    fromShortText,
) where

import Prelude (Eq, Ord, (.), Show (..), String, Maybe (..))

import Control.Applicative ((<$>))
import Control.DeepSeq (NFData(..))
import Data.Data (Data)
import Data.Hashable (Hashable(..))
import Data.Monoid (Monoid(mempty, mappend))
import Data.Semigroup (Semigroup((<>)))
import Data.Text (Text)
import Data.Type.Coercion (Coercion (..))
import Text.Read (Read (..))

import qualified Data.String
import qualified Data.Text as T
import qualified Data.Text.Short as ST
import qualified Language.Haskell.TH.Syntax as TH
import qualified Test.QuickCheck as QC

-- | A JSON object key.
--
-- This is an abstract wrapper around 'Text' used as the key type in
-- 'Data.Aeson.KeyMap.KeyMap' and 'Data.Aeson.Object' (since @aeson-2.0.0.0@),
-- allowing the internal representation to change in the future without
-- breaking user code.
--
-- You can construct a 'Key' using:
--
-- * String literals with @OverloadedStrings@ (via the 'Data.String.IsString' instance), e.g. @"name"@
-- * 'fromText' to convert from a 'Text' value
-- * 'fromString' to convert from a 'String'
-- * 'fromShortText' to convert from a 'ST.ShortText'
--
-- And convert back with 'toText', 'toString', or 'toShortText'.
--
-- @since 2.0.0.0
newtype Key = Key { unKey :: Text }
  deriving (Data)

-- | Convert a 'String' to a 'Key'.
fromString :: String -> Key
fromString = Key . T.pack

-- | Convert a 'Key' to a 'String'.
toString :: Key -> String
toString (Key k) = T.unpack k

-- | Convert a 'Text' to a 'Key'.
fromText :: Text -> Key
fromText = Key

-- | Convert a 'Key' to a 'Text'.
toText :: Key -> Text
toText = unKey

-- | Partially exposed coercion for forwards compatibility.
coercionToText :: Maybe (Coercion Key Text)
coercionToText = Just Coercion
{-# INLINE coercionToText #-}

-- | Convert a 'Key' to a 'ST.ShortText'.
--
-- @since 2.0.2.0
toShortText :: Key -> ST.ShortText
toShortText = ST.fromText . unKey

-- | Convert a 'ST.ShortText' to a 'Key'.
--
-- @since 2.0.2.0
fromShortText :: ST.ShortText -> Key
fromShortText = Key . ST.toText

-------------------------------------------------------------------------------
-- instances
-------------------------------------------------------------------------------

instance Read Key where
    readPrec = fromString <$> readPrec

instance Show Key where
    showsPrec d (Key k) = showsPrec d k

instance Data.String.IsString Key where
    fromString = fromString

-- Note: Data.Aeson.KeyMap relies on Eq, Ord, and Hashable for Key being
-- representationally identical to Text (for unsafeCoerce in toMapText/fromMapText
-- and toHashMapText/fromHashMapText).
deriving newtype instance Eq Key
deriving newtype instance Ord Key
deriving newtype instance Hashable Key

instance NFData Key where
    rnf (Key k) = rnf k

instance Semigroup Key where
    Key x <> Key y = Key (x <> y)

instance Monoid Key where
    mempty = Key mempty
    mappend = (<>)

instance TH.Lift Key where
#if MIN_VERSION_text(1,2,4)
    lift (Key k) = [| Key k |]
#else
    lift k = [| fromString k' |] where k' = toString k
#endif

#if MIN_VERSION_template_haskell(2,17,0)
    liftTyped = TH.unsafeCodeCoerce . TH.lift
#elif MIN_VERSION_template_haskell(2,16,0)
    liftTyped = TH.unsafeTExpCoerce . TH.lift
#endif

-- | @since 2.0.3.0
instance QC.Arbitrary Key where
    arbitrary = fromString <$> QC.arbitrary
    shrink k  = fromString <$> QC.shrink (toString k)

-- | @since 2.0.3.0
instance QC.CoArbitrary Key where
    coarbitrary = QC.coarbitrary . toString

-- | @since 2.0.3.0
instance QC.Function Key where
    function = QC.functionMap toString fromString

{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Data.Aeson (Value (..))
import Data.Aeson.Parser (json, json')
import Data.Aeson.Parser.Internal (jsonEOF, jsonEOF')
import Data.Attoparsec.ByteString (parseOnly)
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Scientific (scientific)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import qualified Data.ByteString.Char8 as BS8

main :: IO ()
main = defaultMain $ testGroup "attoparsec-aeson"
  [ testGroup "control characters in strings"
      [ testCase "raw tab rejected" $ rejectAll "\"\t\""
      , testCase "raw tab after escaped quote rejected" $ rejectAll "\"\\\"\t\""
      , testCase "raw tab after escaped backslash rejected" $ rejectAll "\"\\\\\t\""
      , testCase "raw newline after escape rejected" $ rejectAll "\"\\n\n\""
      , testCase "raw NUL after escape rejected" $ rejectAll "\"\\t\0\""
      , testCase "raw tab after non-ASCII rejected" $ rejectAll "\"\xc3\xa9\t\""
      , testCase "valid escapes accepted" $ do
          assertEqual "json" (Right (String "\"\\\t\n")) (parseOnly jsonEOF "\"\\\"\\\\\\t\\n\"")
          assertEqual "json'" (Right (String "\"\\\t\n")) (parseOnly jsonEOF' "\"\\\"\\\\\\t\\n\"")
      ]
  , testGroup "scientific exponents"
      [ testCase "normal scientific accepted" $ do
          assertEqual "positive" (Right (Number (scientific 15 2))) (parseOnly jsonEOF "1.5e3")
          assertEqual "negative" (Right (Number (scientific (-25) (-4)))) (parseOnly jsonEOF' "-0.25E-2")
      , testCase "exponent > maxBound :: Int rejected" $
          rejectAll (BS8.pack ("1e" ++ show (toInteger (maxBound :: Int) + 1)))
      , testCase "wrapping exponent 2^64+1 rejected" $
          rejectAll (BS8.pack ("1e" ++ show ((2 :: Integer) ^ (64 :: Int) + 1)))
      , testCase "exponent < minBound :: Int rejected" $
          rejectAll (BS8.pack ("1.1e" ++ show (toInteger (minBound :: Int))))
      , testCase "incomplete exponent rejected" $ do
          rejectAll "1e"
          rejectAll "1e+"
          rejectAll "1e-"
      ]
  ]
  where
    rejectAll :: ByteString -> IO ()
    rejectAll bs = do
      assertBool ("json should reject: " ++ show bs) (isLeft (parseOnly json bs))
      assertBool ("json' should reject: " ++ show bs) (isLeft (parseOnly json' bs))
      assertBool ("jsonEOF should reject: " ++ show bs) (isLeft (parseOnly jsonEOF bs))
      assertBool ("jsonEOF' should reject: " ++ show bs) (isLeft (parseOnly jsonEOF' bs))

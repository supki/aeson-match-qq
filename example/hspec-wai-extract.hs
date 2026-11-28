#!/usr/bin/env stack
{- stack
    --resolver lts-23.28
    script
    --package aeson
    --package aeson-value-qq
    --package hspec
    --package hspec-wai
    --package http-types
    --package text
    --package wai
    --package wai-extra
    --package aeson-match-qq
-}
--
-- This example shows how to extract data from JSON documents using aeson-match-qq
-- with hspec-wai and decode a named capture with extractValue and extractDecoded.
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wall #-}
module Main (main) where

import Aeson.Match.QQ
  ( Matcher
  , Captures
  , qq
  , match
  , extractValue
  , extractDecoded
  , prettyError
  )
import Aeson.Value.QQ qualified as Value (qq)
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Network.HTTP.Types (ok200)
import Network.Wai (Application, responseLBS)
import Network.Wai.Test (SResponse, simpleBody)
import Test.Hspec (Spec, hspec, it, shouldBe)
import Test.Hspec.Wai


main :: IO ()
main =
  hspec spec

spec :: Spec
spec =
  with (pure app) $
    it "matches JSON and extracts data from it" $ do
      captures <- get "/" `shouldMatchJson`
        ( 200
        , [qq|
            { "people":
              (unordered)
              [ { "name": "Drew"
                , "hobbies":
                  [ { "name": _drew's-first-hobby's-name }
                  , ...
                  ]
                }
              , ...
              ]
            , ...
            }
          |]
        )
      liftIO (extractValue @"drew's-first-hobby's-name" captures `shouldBe` Aeson.String "bridge")
      liftIO (extractDecoded @"drew's-first-hobby's-name" captures `shouldBe` Right ("bridge" :: Text))

shouldMatchJson
  :: WaiSession st SResponse
  -> (Int, Matcher names)
  -> WaiSession st (Captures names)
action `shouldMatchJson` (code, matcher) = do
  res <- action
  pure res `shouldRespondWith` 200
    { matchStatus = code
    , matchBody = matchJson matcher
    }
  let Just val = Aeson.decode (simpleBody res)
      Right x = match matcher val
  pure x

matchJson :: Matcher names -> MatchBody
matchJson val = MatchBody matcher
 where
  matcher _headers body = do
    case Aeson.decode body of
      Just json ->
        case match val json of
          Left failures ->
            Just (pp failures)
          Right _ ->
            Nothing
      Nothing ->
        Just "response body is not a JSON document"
   where
    pp failures =
      foldMap (\err -> prettyError err <> "\n") failures

app :: Application
app _req resf =
  resf (responseLBS ok200 [] (Aeson.encode value))

value :: Aeson.Value
value =
  [Value.qq|
    { "foo": "Hello"
    , "bar": 1
    , "baz": "More stuff"
    , "people":
      [ { "name": "Drew"
        , "hobbies":
          [ { "name": "bridge" }
          , { "name": "haskell" }
          ]
        }
      , { "name": "Jane"
        , "hobbies":
          [ { "name": "chess" }
          , { "name": "ocaml" }
          ]
        }
      ]
    }
  |]

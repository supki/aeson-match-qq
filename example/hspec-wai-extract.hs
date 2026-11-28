#!/usr/bin/env stack
{- stack
    --resolver lts-23.28
    script
    --package aeson
    --package aeson-qq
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
-- with hspec-wai and decode a named capture with getJson.
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wall #-}
module Main (main) where

import           Aeson.Match.QQ (Captures, Matcher, getJson, match, prettyError, qq)
import qualified Data.Aeson as Aeson
import           Data.Aeson.QQ (aesonQQ)
import           Data.Text (Text)
import           Network.HTTP.Types (ok200)
import           Network.Wai (Application, responseLBS)
import           Network.Wai.Test (SResponse, simpleBody)
import           Test.Hspec (Spec, hspec, it, shouldBe)
import           Test.Hspec.Wai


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
                  [ { "name": _firstHobbyName }
                  , ...
                  ]
                }
              , ...
              ]
            , ...
            }
          |]
        )
      liftIO (getJson @"firstHobbyName" captures `shouldBe` Right ("bridge" :: Text))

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
    let Just json = Aeson.decode body
    case match val json of
      Left failures ->
        pure (pp failures)
      Right _ ->
        Nothing
   where
    pp failures =
      foldMap (\err -> prettyError err <> "\n") failures

app :: Application
app _req resf =
  resf (responseLBS ok200 [] (Aeson.encode value))

value :: Aeson.Value
value =
  [aesonQQ|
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

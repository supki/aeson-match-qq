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
    --package aeson-match-qq
-}
--
-- This example shows how to integrate aeson-match-qq with hspec-wai.
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# OPTIONS_GHC -Wall #-}
module Main (main) where

import Aeson.Match.QQ (Matcher, match, prettyError, qq)
import Aeson.Value.QQ qualified as Value (qq)
import Data.Aeson qualified as Aeson
import Network.HTTP.Types (ok200)
import Network.Wai (Application, responseLBS)
import Test.Hspec (Spec, hspec, it)
import Test.Hspec.Wai


main :: IO ()
main =
  hspec spec

spec :: Spec
spec =
  with (pure app) $
    it "matches JSON" $
      get "/" `shouldRespondWith` 200
        { matchBody = matchJson [qq|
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
        }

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

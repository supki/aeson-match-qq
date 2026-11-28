#!/usr/bin/env stack
{- stack
    --resolver lts-23.28
    script
    --package aeson
    --package aeson-qq
    --package text
    --package aeson-match-qq
-}
--
-- This example shows how to extract some data from a nested JSON value.
--
-- Inspired by https://blog.drewolson.org/easy-json
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wall #-}
module Main (main) where

import           Aeson.Match.QQ (Matcher, getJson, match, qq)
import qualified Data.Aeson as Aeson
import           Data.Aeson.QQ (aesonQQ)
import           Data.Text (Text)


main :: IO ()
main =
  case match matcher value of
    Right matched
      | Right hobby <- getJson @"firstHobbyName" matched ->
        print (hobby :: Text)
    _ ->
      error "sometimes, matchers fail"

matcher :: Matcher '["firstHobbyName"]
matcher =
  [qq|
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

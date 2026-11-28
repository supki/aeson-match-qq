{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
module Aeson.Match.QQ
  ( match
  , qq
  , Matcher
  , Captures(..)
  , HasCapture
  , extractValue
  , extractDecoded

  , Error(..)
  , TypeMismatch(..)
  , Mismatch(..)
  , MissingPathElem(..)
  , ExtraArrayValues(..)
  , ExtraObjectValues(..)
  , prettyError

  , MatcherAST(..)
  , Array
  , Object
  , Box(..)
  , Type(..)
  , Path(..)
  , PathElem(..)

  , parse
  ) where

import Control.Monad (filterM)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson (parseEither)
import Data.List.NonEmpty (NonEmpty)
import Data.String (IsString(..))
import Data.Text.Encoding qualified as Text
import Language.Haskell.TH.Quote (QuasiQuoter(..))
import Language.Haskell.TH.Syntax (isExtEnabled)
import Text.PrettyPrint qualified as PP (render)
import Text.PrettyPrint.HughesPJClass qualified as PP (Pretty(..))

import Aeson.Match.QQ.Internal.Box (Box(..), Array, Object)
import Aeson.Match.QQ.Internal.Captures (Captures(..), HasCapture, extractValue)
import Aeson.Match.QQ.Internal.Match
  ( Error(..)
  , TypeMismatch(..)
  , Mismatch(..)
  , MissingPathElem(..)
  , ExtraArrayValues(..)
  , ExtraObjectValues(..)
  , Path(..)
  , PathElem(..)
  )
import Aeson.Match.QQ.Internal.Parse (parse)
import Aeson.Match.QQ.Internal.Value (MatcherAST(..))
import Aeson.Match.QQ.Internal.Type (Type(..))
import Aeson.Match.QQ.Internal.Matcher (Matcher, quoteMatcher)
import Aeson.Match.QQ.Internal.Matcher qualified as Matcher


-- | Match a JSON value, returning hole captures indexed by their names.
match
  :: Matcher names
  -> Aeson.Value
  -> Either (NonEmpty Error) (Captures names)
match = Matcher.match

-- | Construct a 'Matcher'. Requires @DataKinds@ and @QuasiQuotes@ at the use site.
qq :: QuasiQuoter
qq = QuasiQuoter
  { quoteExp = \str -> do
      exts <- reifyEnabledExtensions
      case parse exts (Text.encodeUtf8 (fromString str)) of
        Left err ->
          fail ("Aeson.Match.QQ.qq: " ++ err)
        Right val ->
          quoteMatcher val
  , quotePat =
      \_ -> error "Aeson.Match.QQ.qq: no quotePat"
  , quoteType =
      \_ -> error "Aeson.Match.QQ.qq: no quoteType"
  , quoteDec =
      \_ -> error "Aeson.Match.QQ.qq: no quoteDec"
  }
 where
  reifyEnabledExtensions =
    filterM isExtEnabled [minBound .. maxBound]

-- | Look up a capture using visible type application: @extractDecoded \@"name" captures@.
extractDecoded
  :: forall name names r
   . (HasCapture name names, Aeson.FromJSON r)
  => Captures names
  -> Either String r
extractDecoded =
  Aeson.parseEither Aeson.parseJSON . extractValue @name

-- | Pretty print an 'Error'.
prettyError :: Error -> String
prettyError =
  PP.render . PP.pPrint

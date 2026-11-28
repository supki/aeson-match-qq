{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}
module Aeson.Match.QQ.Internal.Parse.CollectNames
  ( CollectNamesError(..)
  , collectNames
  ) where

import Control.Monad (foldM)
import Data.List qualified as List
import Data.HashMap.Strict qualified as HashMap
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Prelude hiding (any, exp, null)

import Aeson.Match.QQ.Internal.Box (Box(..))
import Aeson.Match.QQ.Internal.Parse (Parsed(..))


data CollectNamesError
  = DuplicateHoleName Text
    deriving (Show, Eq)

-- | Collect named holes in ascending order, rejecting duplicate names anywhere in the tree.
collectNames :: Parsed -> Either CollectNamesError [Text]
collectNames =
  fmap Set.toAscList . go Set.empty
 where
  go seen = \case
    Var name
      | Text.null name ->
          Right seen
      | name `Set.member` seen ->
          Left (DuplicateHoleName name)
      | otherwise ->
          Right (Set.insert name seen)
    Sig _ _ val ->
      go seen val
    Array box ->
      foldM go seen (values box)
    ArrayUO box ->
      foldM go seen (values box)
    Object box ->
      -- sort keys so the first reported duplicate is deterministic too
      foldM (foldM go) seen (map snd (List.sortOn fst (HashMap.toList (values box))))
    Null -> Right seen
    Bool _ -> Right seen
    Number _ -> Right seen
    String _ _ -> Right seen
    Ext _ -> Right seen

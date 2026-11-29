{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
module Aeson.Match.QQ.Internal.Captures
  ( Captures(..)
  , HasCapture
  , extractValue
  ) where

import Data.Aeson qualified as Aeson
import GHC.TypeLits (Symbol, TypeError, ErrorMessage(..))


-- | JSON values indexed by their hole names.
data Captures (names :: [Symbol]) where
  CEmpty :: Captures '[]
  CCons :: Aeson.Value -> Captures names -> Captures (name ': names)

deriving instance Eq (Captures names)
deriving instance Show (Captures names)


-- | Look up a capture using visible type application: @extractValue \@"name" captures@.
class HasCapture (name :: Symbol) (names :: [Symbol]) where
  extractValue :: Captures names -> Aeson.Value

instance {-# OVERLAPPING #-} HasCapture name (name ': names) where
  extractValue (CCons value _) = value

instance HasCapture name names => HasCapture name (other ': names) where
  extractValue (CCons _ rest) = extractValue @name @names rest

instance TypeError ('Text "No capture named " ':<>: 'ShowType name)
  => HasCapture name '[] where
  extractValue _ =
    error "unreachable"

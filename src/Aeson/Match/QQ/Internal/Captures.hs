{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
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


-- | A constraint that requires that a hole name occurs in the captures.
type HasCapture name names = CaptureAt (CapturePosition name names) names


-- | Look up a capture using visible type application: @get \@"name" captures@.
extractValue :: forall name names. HasCapture name names => Captures names -> Aeson.Value
extractValue = captureAt @(CapturePosition name names)


data Position = Here | There Position


type family CapturePosition (name :: Symbol) (names :: [Symbol]) :: Position where
  CapturePosition name '[] =
    TypeError ('Text "No capture named " ':<>: 'ShowType name)
  CapturePosition name (name ': names) = 'Here
  CapturePosition name (other ': names) = 'There (CapturePosition name names)


class CaptureAt (position :: Position) (names :: [Symbol]) where
  captureAt :: Captures names -> Aeson.Value

instance CaptureAt 'Here (name ': names) where
  captureAt (CCons value _) = value

instance CaptureAt position names => CaptureAt ('There position) (name ': names) where
  captureAt (CCons _ rest) = captureAt @position rest

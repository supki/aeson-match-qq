module SpecHelper.NoCaptureQQ (qq) where

import Control.Monad (filterM)
import Data.String (fromString)
import Data.Text.Encoding qualified as Text
import Language.Haskell.TH.Quote (QuasiQuoter(..))
import Language.Haskell.TH.Syntax (isExtEnabled)

import Aeson.Match.QQ qualified as Match (qq)
import Aeson.Match.QQ.Internal.Parse (parse)
import Aeson.Match.QQ.Internal.Value (quote)


-- A quasiquoter without capturing machinery.
qq :: QuasiQuoter
qq = Match.qq
  { quoteExp = \str -> do
      exts <- filterM isExtEnabled [minBound .. maxBound]
      parsed <- either fail pure (parse exts (Text.encodeUtf8 (fromString str)))
      quote parsed
  }

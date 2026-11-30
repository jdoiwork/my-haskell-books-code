-- ANCHOR: all
{-# LANGUAGE DataKinds #-}
-- 🚧 A window for others with one route too many: someone added a way
--    to rate a work from outside. ReadOnly stops it at compile time.
-- 道が1つ多い、ほかの人のための窓口：だれかが、外から評価を付ける道を
-- 足してしまった。ReadOnly が、コンパイルのときに止める
module ShareWrites where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Generics (Generic)
import Servant.API

import Tsundoku.Share
import Tsundoku.Share.Routes (readOnly)

data Leaky mode = Leaky
  { works :: mode :- "works" :> Get '[JSON] [SharedSummary]
  , rate  :: mode :- "works" :> Capture "key" Text :> "rating"
                             :> ReqBody '[JSON] Int :> PutNoContent
  }
  deriving stock Generic

leakyApi :: Proxy (NamedRoutes Leaky)
leakyApi = readOnly (Proxy :: Proxy (NamedRoutes Leaky))
-- ANCHOR_END: all

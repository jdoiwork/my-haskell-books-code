-- ANCHOR: all
-- ANCHOR: header
{-# LANGUAGE DataKinds        #-}
{-# LANGUAGE NoFieldSelectors #-}
-- | The gathering server's routes. It only reads too: checked by the same
--   ReadOnly as the window of each shelf.
-- 集めるサーバーの道。これも読むだけ：本棚ごとの窓口と同じ ReadOnly で
-- 確かめる
module Tsundoku.Gather.Routes
  ( GatherRoutes (..)
  , GatherApi
  , gatherApi
  ) where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Generics (Generic)
import Servant.API

import Tsundoku.Gather
import Tsundoku.Share.Routes (readOnly)
-- ANCHOR_END: header

-- ANCHOR: routes
-- 🏛️ The club, one work's meeting (as one member sees it), and the works
--    the same people liked.
-- 読書会の全体、1つの作品の読書会（メンバーの1人の目で）、同じ人たちが
-- すきだった作品
data GatherRoutes mode = GatherRoutes
  { club  :: mode :- "club" :> Get '[JSON] Club
  , meet  :: mode :- "club" :> "works" :> Capture "key" Text
                    :> QueryParam "as" Text :> Get '[JSON] Meeting
  , alike :: mode :- "club" :> "works" :> Capture "key" Text
                    :> "alike" :> Get '[JSON] [Alike]
  }
  deriving stock Generic

type GatherApi = NamedRoutes GatherRoutes

gatherApi :: Proxy GatherApi
gatherApi = readOnly (Proxy :: Proxy GatherApi)
-- ANCHOR_END: routes
-- ANCHOR_END: all
